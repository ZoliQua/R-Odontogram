# The WHO 2013 modified Community Periodontal Index, and loss of attachment.
#
# WHY THIS IS A SEPARATE FILE FROM `R/indices-cpi.R`.
#
# Because it is a separate index, not a second view of the same one. The 1982
# index in `cpi_sextants()` reduces a mouth to six numbers on one 0-4 scale.
# The 5th edition of the WHO manual (Oral health surveys: basic methods, WHO,
# Geneva, 2013) replaced that with three measurements on three scales:
#
#   gingival bleeding   per TOOTH, 0-1, every tooth in the mouth
#   pocket depth        per TOOTH, 0-2, every tooth in the mouth
#   loss of attachment  per SEXTANT, 0-4, from the index teeth
#
# A 2013 "code 2" is a pocket of 6 mm or more. A 1982 "code 2" is calculus.
# Putting them in one function, or one column, would be an invitation to add
# the wrong pair of numbers together. The two files share the sextant map and
# the presence rule from `R/indices-cpi.R`, which is all they have in common.
#
# WHAT THE 2013 EDITION CHANGED, AND WHY IT MATTERS HERE.
#
#   - Calculus is gone from the index. The manual gives the reason outright:
#     "Presence of calculus is not recorded because it is not a disease per
#     se." So there is no calculus column below, and that is the manual's
#     decision rather than a limit of this chart.
#   - Treatment need is gone. The manual states that recording specific dental
#     treatment needs for individual teeth is no longer recommended, and its
#     periodontal chapter carries no TN table. See `cpi_sextants()`.
#   - Bleeding and pocketing became per-tooth and full-mouth, with the stated
#     rationale that dentition status is already assessed on every tooth so
#     the same examination should be made of the periodontium.
#   - Loss of attachment stayed on the six sextants and the index teeth, which
#     is why `cpi_attachment_loss()` defaults to `teeth = "index"` while
#     `cpi_modified()` has no `teeth` argument at all. That asymmetry is the
#     manual's, not a design choice here.
#
# THIRD MOLARS DIFFER BETWEEN THE TWO FILES, ON PURPOSE.
#
# `cpi_sextants()` leaves them out by default, which is the 1982 index's own
# rule. Both functions here put them IN by default, because the 2013 manual is
# explicit where the older sources are not: its assessment form rules a
# per-tooth grid running 18 through 28 and 48 through 38, so the full-mouth
# examination is 32 positions; and it writes the attachment-loss sextants out
# by number as 18-14, 13-23, 24-28, 38-34, 33-43 and 44-48, third molars
# included. The inconsistency between the two files is the sources', and
# silently harmonising it would misreport one index or the other.
#
# WHAT IS NOT IMPLEMENTED.
#
#   - Score 9, "tooth excluded". The manual illustrates it with a crowned
#     tooth, so it is an examiner's judgment that probing this tooth would not
#     mean what it usually means. This document records no such judgment, and
#     there is no field to infer it from. `present = FALSE` therefore covers
#     only the manual's X, "tooth not present".
#   - The age gate. The manual does not record pockets or attachment loss
#     below 15 years of age, and the assessment form repeats it in a footnote.
#     That is an instruction to the examiner about what to collect, not a rule
#     for scoring what was collected. A chart of a 12-year-old that carries
#     probing depths is a chart somebody probed, and blanking those depths
#     here would discard recorded measurements to enforce a protocol that was
#     already departed from. The rule is documented on both functions so a
#     caller building a survey dataset can apply it to their own cohort, and
#     `chart$case$age` is where the age would come from.

#' Whether a loss-of-attachment reading is within a CPI probe band
#'
#' The 2013 codes are read off the probe's markings rather than measured, so
#' each is a band: the black band is 3.5 to 5.5 mm and the rings sit at 8.5
#' and 11.5 mm. This document stores millimetres, so the bands are applied as
#' the published figures.
#'
#' @param cal The largest clinical attachment level in the sextant, in mm.
#' @return The code, 0 to 4.
#' @noRd
cal_band_code <- function(cal) {
  if (cal >= 12) {
    4L
  } else if (cal >= 9) {
    3L
  } else if (cal >= 6) {
    2L
  } else if (cal >= 4) {
    1L
  } else {
    0L
  }
}

#' WHO 2013 modified Community Periodontal Index, by tooth
#'
#' Gingival bleeding and pocket depth scored on every tooth in the mouth, which
#' is what the 5th edition of the WHO oral health surveys manual replaced the
#' sextant index with.
#'
#' @section The two scales:
#'
#' They are separate scores and neither subsumes the other, so a tooth that
#' bleeds without pocketing is `bleeding_code = 1` with `pocket_code = 0`.
#'
#' \describe{
#'   \item{`bleeding_code` 0}{No bleeding on probing.}
#'   \item{`bleeding_code` 1}{Bleeding on probing.}
#'   \item{`pocket_code` 0}{No pocket of 4 mm or more.}
#'   \item{`pocket_code` 1}{A pocket of 4 to 5 mm.}
#'   \item{`pocket_code` 2}{A pocket of 6 mm or more.}
#' }
#'
#' @section How this differs from cpi_sextants:
#'
#' [cpi_sextants()] implements the original 1982 index, which reduces the mouth
#' to six numbers on a single 0-4 scale where 2 means calculus. This function
#' implements what replaced it. **The codes are not comparable.** A `2` here is
#' a pocket of 6 mm or more; a `2` there is calculus, a criterion the 2013
#' manual removed outright on the grounds that calculus is not a disease. Do
#' not place the two in one column or compare one against the other.
#'
#' Use [cpi_sextants()] to reproduce or compare against a survey that used the
#' older index, and this function for the current protocol.
#'
#' @section Absent, unexamined, and excluded:
#'
#' A position with no tooth is `present = FALSE`, which is the manual's `X`.
#' Its codes are `NA`, because there was nothing to score.
#'
#' A tooth that is present but was never probed is `present = TRUE` with
#' `sites_probed = 0` and `NA` codes. That is not a `0`: a `0` reports that
#' somebody looked and found nothing.
#'
#' The manual's third state, score `9` for an excluded tooth, is **not
#' produced**, because it is an examiner's judgment -- the manual illustrates
#' it with a crowned tooth -- and this document records no such judgment. If
#' your protocol excludes teeth, exclude them from the returned frame.
#'
#' Implants are `present = FALSE`. They are physically there and they do have a
#' probeable sulcus, which is exactly why they are left out: peri-implant
#' probing is a different index with different thresholds, and
#' [peri_implant_status()] is where it lives. The same rule governs
#' [cpi_sextants()] and the reasoning is set out there.
#'
#' Bleeding is read from the same depth-gated site table as [bop_percent()], so
#' a bleeding mark at a site carrying no probing depth is not counted.
#'
#' @section The age rule, which is not applied:
#'
#' The manual does not record pocket depth below 15 years of age. That governs
#' what an examiner collects, not how a collected record is scored, so this
#' function scores what the chart carries and does not blank it. A chart of a
#' 12-year-old holding probing depths is a chart somebody probed; discarding
#' those depths to enforce a protocol already departed from would lose data
#' without making the record conform. Apply the rule to your own cohort if you
#' are building a survey dataset; `chart$case$age` carries the age.
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars are in scope. `TRUE` by default,
#'   because the 2013 assessment form rules a per-tooth grid running 18 through
#'   28 and 48 through 38. Note that [cpi_sextants()] defaults the other way,
#'   following the older index's own rule.
#' @return A data frame with one row per tooth position, in sextant order, and
#'   the columns `tooth`, `sextant`, `present`, `sites_probed`, `max_pd`,
#'   `bleeding`, `bleeding_code` and `pocket_code`.
#' @references
#' World Health Organization (2013). *Oral health surveys: basic methods*,
#' 5th edition. Geneva: World Health Organization. Section 1.5.5.2 and Annex 3.
#' @seealso [cpi_sextants()] for the 1982 index this replaced,
#'   [cpi_attachment_loss()] for the third measurement the 2013 manual defines,
#'   and [bop_percent()] for whole-mouth bleeding without the per-tooth
#'   reduction.
#' @examples
#' chart <- read_odontogram(system.file(
#'   "extdata", "periodontal-record.json",
#'   package = "odontogram"
#' ))
#' scores <- cpi_modified(chart)
#' head(scores)
#'
#' # The manual's own summary statistics: how many teeth bleed, and how many
#' # carry a pocket of 6 mm or more.
#' sum(scores$bleeding_code == 1, na.rm = TRUE)
#' sum(scores$pocket_code == 2, na.rm = TRUE)
#' @export
cpi_modified <- function(chart, third_molars = TRUE) {
  stop_if_not_chart(chart)
  stop_if_not_flag(third_molars, "third_molars")

  sites <- perio_sites_table(chart, third_molars = third_molars)

  rows <- lapply(names(.cpi_sextant_teeth), function(sextant) {
    scope <- .cpi_sextant_teeth[[sextant]]
    if (!third_molars) {
      scope <- scope[!is_third_molar(scope)]
    }

    lapply(scope, function(tooth) {
      # A position the document says nothing about holds an erupted natural
      # tooth, the same default `present_teeth()` and `cpi_sextants()` take.
      present <- cpi_examinable(chart$teeth[[tooth]])
      at_tooth <- sites[sites$tooth == tooth, , drop = FALSE]
      probed <- nrow(at_tooth)

      bleeding <- probed > 0L && any(at_tooth$bop)
      max_pd <- if (probed > 0L) max(at_tooth$pd) else NA_real_

      # Absent is X and unprobed is nothing at all; neither is a zero, and a
      # zero is a positive finding of health.
      scorable <- present && probed > 0L
      bleeding_code <- if (!scorable) NA_integer_ else if (bleeding) 1L else 0L
      pocket_code <- if (!scorable) {
        NA_integer_
      } else if (max_pd >= 6) {
        2L
      } else if (max_pd >= 4) {
        1L
      } else {
        0L
      }

      data.frame(
        tooth = tooth,
        sextant = as.integer(sextant),
        present = present,
        sites_probed = probed,
        max_pd = max_pd,
        bleeding = bleeding,
        bleeding_code = bleeding_code,
        pocket_code = pocket_code,
        stringsAsFactors = FALSE
      )
    })
  })

  do.call(rbind, unlist(rows, recursive = FALSE))
}

#' WHO loss of attachment, by sextant
#'
#' The largest clinical attachment level in each of the six sextants, banded
#' onto the WHO 0-4 scale, read from the index teeth as the 2013 manual
#' specifies.
#'
#' @section The codes:
#'
#' \describe{
#'   \item{0}{0 to 3 mm.}
#'   \item{1}{4 to 5 mm; the CEJ lies within the probe's black band.}
#'   \item{2}{6 to 8 mm; the CEJ lies between the band and the 8.5 mm ring.}
#'   \item{3}{9 to 11 mm; the CEJ lies between the 8.5 and 11.5 mm rings.}
#'   \item{4}{12 mm or more; the CEJ lies beyond the 11.5 mm ring.}
#'   \item{X}{A sextant with fewer than two teeth, reported as `excluded`.}
#' }
#'
#' The bands are read off the probe rather than measured. This document stores
#' millimetres, so the bands are reconstructed from the published figures and a
#' reading of 5.5 mm is a number here where it was a ring position there.
#'
#' Attachment level is `pd + gm`, as everywhere else in this package; see
#' [perio_classification()] for what that sum means and where it comes from.
#'
#' @section What the index is for, and is not for:
#'
#' The manual is blunt about this and it is worth repeating: the system
#' estimates lifetime accumulated destruction of the periodontal attachment so
#' that population groups can be compared, and **it is not designed to describe
#' the full extent of loss of attachment in an individual**. For one patient,
#' read the site table or [perio_classification()] instead.
#'
#' @section Which teeth are read:
#'
#' `teeth = "index"`, the default and the manual's own instruction, reads the
#' ten index teeth: 17, 16, 11, 26, 27 above and 47, 46, 31, 36, 37 below. The
#' two molars of a posterior sextant are paired, and a missing one gets no
#' replacement, so a sextant holding just one of its index molars is read from
#' that molar alone.
#'
#' Where a sextant qualifies for examination but holds no index tooth at all,
#' the manual substitutes: every tooth present in that sextant is examined and
#' the highest score stands for the sextant. The `substituted` column flags
#' each sextant read that way. Substitution needs a qualifying sextant, so it
#' never rescues an excluded one.
#'
#' `teeth = "all"` reads every tooth in the sextant. That is not a WHO protocol
#' for this measurement; it is offered because this document records full-mouth
#' attachment levels and a reader may want the sextant maximum without the
#' index-tooth sampling. Expect it to be higher.
#'
#' @section Absent data:
#'
#' A sextant that qualifies for examination but carries no attachment reading
#' gets `code = NA` -- the manual's score 9, "not recorded" -- and not a 0.
#' `excluded` is the separate state the manual writes as `X`.
#'
#' @section The age rule, which is not applied:
#'
#' The manual does not record attachment loss below 15 years of age, and its
#' assessment form repeats this in a footnote. As with [cpi_modified()], that
#' governs collection rather than scoring, so a chart carrying the readings is
#' scored and `chart$case$age` is left for the caller to act on.
#'
#' @param chart An [odontogram_chart()].
#' @param teeth Which teeth the protocol reads: `"index"` for the ten index
#'   teeth, the manual's instruction and the default, or `"all"` for every
#'   tooth in the sextant.
#' @param third_molars Whether third molars are in scope. `TRUE` by default,
#'   because the 2013 manual writes the attachment-loss sextants out by number
#'   as 18-14, 13-23, 24-28, 38-34, 33-43 and 44-48. Neither index set holds a
#'   third molar, so under `teeth = "index"` this changes only which teeth
#'   count toward the exclusion threshold and which are read after a
#'   substitution.
#' @return A data frame with one row per sextant and the columns `sextant`,
#'   `teeth_present`, `teeth_scored`, `sites_probed`, `max_cal`, `code`,
#'   `excluded` and `substituted`.
#' @references
#' World Health Organization (2013). *Oral health surveys: basic methods*,
#' 5th edition. Geneva: World Health Organization. Section 1.5.5.3, Fig. 7 and
#' Annex 3.
#' @seealso [cpi_modified()] for the per-tooth half of the same protocol,
#'   [cpi_sextants()] for the 1982 index, and [perio_classification()] for a
#'   staging that reads every site rather than a sample.
#' @examples
#' chart <- read_odontogram(system.file(
#'   "extdata", "periodontal-record.json",
#'   package = "odontogram"
#' ))
#' cpi_attachment_loss(chart)
#'
#' # Without the index-tooth sampling, which is not a WHO protocol for this
#' # measurement but shows what the sampling costs.
#' cpi_attachment_loss(chart, teeth = "all")
#' @export
cpi_attachment_loss <- function(chart, teeth = c("index", "all"),
                                third_molars = TRUE) {
  stop_if_not_chart(chart)
  teeth <- match.arg(teeth)
  stop_if_not_flag(third_molars, "third_molars")

  sites <- perio_sites_table(chart, third_molars = third_molars)

  rows <- lapply(names(.cpi_sextant_teeth), function(sextant) {
    scope <- .cpi_sextant_teeth[[sextant]]
    if (!third_molars) {
      scope <- scope[!is_third_molar(scope)]
    }
    present <- Filter(function(tooth) cpi_examinable(chart$teeth[[tooth]]), scope)

    scored <- if (identical(teeth, "all")) {
      present
    } else {
      intersect(present, .cpi_index_teeth[["index"]])
    }

    excluded <- length(present) < 2L

    # WHO 2013 s1.5.5.3, the same rule `cpi_sextants()` applies: a sextant
    # qualifying for examination that holds no index tooth is read from every
    # tooth present in it instead.
    substituted <- !excluded && !identical(teeth, "all") && length(scored) == 0L
    if (substituted) {
      scored <- present
    }

    in_sextant <- sites[sites$tooth %in% scored, , drop = FALSE]
    max_cal <- if (nrow(in_sextant) > 0L) max(in_sextant$cal) else NA_real_

    code <- if (excluded || nrow(in_sextant) == 0L) {
      NA_integer_
    } else {
      cal_band_code(max_cal)
    }

    data.frame(
      sextant = as.integer(sextant),
      teeth_present = length(present),
      teeth_scored = length(scored),
      sites_probed = nrow(in_sextant),
      max_cal = max_cal,
      code = code,
      excluded = excluded,
      substituted = substituted,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rows)
}
