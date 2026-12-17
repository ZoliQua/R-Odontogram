# The WHO Community Periodontal Index, by sextant.
#
# WHAT IS BUILT HERE AND WHAT IS DELIBERATELY NOT.
#
# The index codes are built. The *treatment need* half of CPITN is NOT, and
# that is a decision rather than an omission -- see `cpi_sextants()`.
#
# Reading the sources was the substance of this file. The 1982 paper that
# defines CPITN (Ainamo et al., Int Dent J 32:281-291, PMID 6958657) is not
# open access, and the WHO manuals that carry the operational protocol are
# served from iris.who.int behind an HTTP 403. So each rule below is marked
# with where it comes from, and the rules that could NOT be sourced are not
# implemented rather than guessed:
#
#   SOURCED, and implemented:
#     - six sextants, the posterior ones distal to the canines
#     - the sextant's score is the WORST finding in it, which is what the
#       original index records (Lorenzo-Erro et al. 2022 contrast the original
#       with the Brazilian national-survey modification that reports every
#       tooth: "not only the worst situation as the original CPI index does")
#     - codes 0-4 as bleeding / calculus / 4-5 mm pocket / 6 mm or deeper
#     - X for a sextant with fewer than two teeth
#     - third molars excluded, and no third molar appears in either index set
#
#     - the ten epidemiological index teeth, and the six for populations under
#       20. These came from the index's OWN AUTHOR rather than from a
#       secondary source: Ainamo, Nordblad & Kallio (1984) set out to find the
#       right way to apply CPITN under age 20, and their abstract names both
#       sets outright -- "the CPITN epidemiological index teeth (17, 16; 11;
#       26, 27; 37, 36; 31; 46, 47), and of teeth 16, 11, 26, 36, 31, 46".
#       The semicolons are the sextant grouping: two molars per posterior
#       sextant, one incisor per anterior one. That paper also supplies the
#       REASON for the shorter set, which matters more than the list -- false
#       pockets around erupting teeth, "most frequent around mandibular and
#       maxillary second molars" at 12 and 17 -- and it independently
#       confirms that scoring "all teeth in the sextant" is a protocol arm
#       Ainamo himself evaluated, not a liberty taken here.
#
#   NOT SOURCED, and therefore NOT implemented:
#     - the treatment-need mapping. See `cpi_sextants()`.
#     - the substitution rule. Secondary descriptions say that where a
#       qualifying sextant holds no index tooth, the remaining teeth are
#       examined instead and their worst score stands for the sextant. That
#       is plausible and it could not be confirmed, so it is not applied: an
#       index-tooth run over a sextant whose index teeth are gone returns NA,
#       which says the protocol had nothing to read there rather than
#       silently falling back to a different protocol.
#     - "not indicated for extraction", which qualifies the sextant-exclusion
#       rule in several descriptions. That is a treatment decision, and a
#       chart records a mouth. Same reasoning as Applegate's rules 1-4 in
#       `R/indices-occlusion.R`.
#     - the third-molar exception, "unless functioning in place of second
#       molars". Whether a third molar has taken a second molar's place is a
#       judgment about function that no field of this document carries.
#
# WHAT THE CHART CANNOT SEE.
#
# Code 2 is "calculus OR OTHER PLAQUE-RETENTIVE FACTOR". The document records
# calculus, as a per-tooth boolean covering supra- and subgingival alike, and
# records no overhanging restoration margin or other retentive factor at all.
# So code 2 here means calculus. A sextant whose only code-2 finding is an
# overhanging margin scores lower here than an examiner would score it, and
# that is a floor on this implementation, not a scoring choice.
#
# The original is read off a WHO probe whose black band runs 3.5 to 5.5 mm,
# so an examiner judges code 3 by seeing part of the band and code 4 by the
# band disappearing -- "a probe that does not allow measurement in
# millimeters" (Lorenzo-Erro et al. 2022). This document stores millimetres,
# so the band is reconstructed from the published 4-5 mm and 6 mm figures.
# That is the standard reconstruction every digital-record study makes, and
# it is not the same measurement: a depth recorded as 5.5 mm is a number here
# and was a band position there.
#
# WHY A SIXTH DEFINITION OF "PRESENT".
#
# `R/indices-occlusion.R` needed four, and the periodontal reduction's own
# rule was a fifth. CPI needs a sixth, and it is not pedantry:
#
#   - `present_teeth()` reads the published 2017 extent denominator, where an
#     extraction socket and an unerupted tooth are PRESENT positions and an
#     implant is absent. For CPI's sextant count that is wrong twice over: a
#     socket has no tooth to probe and an unerupted tooth cannot be probed.
#   - An implant is excluded here too, but for the opposite reason. It is
#     physically present and it does have a probeable sulcus -- which is the
#     point. Peri-implant probing is a different index with different
#     thresholds, handled by `peri_implant_indices()` and
#     `peri_implant_status()`. Scoring an implant with CPI codes would report
#     a periodontal finding on a tooth that has no periodontium.
#
# So CPI counts erupted natural teeth. A sextant holding two implants and no
# natural teeth is X: there is nothing in it this index can examine.

# Ainamo, Nordblad & Kallio (1984), quoted above. Note that neither set holds
# a third molar, so `third_molars` only ever changes which teeth count toward
# the sextant-exclusion threshold when an index protocol is in use.
.cpi_index_teeth <- list(
  index = c("17", "16", "11", "26", "27", "37", "36", "31", "46", "47"),
  `index-under-20` = c("16", "11", "26", "36", "31", "46")
)

.cpi_sextant_teeth <- list(
  `1` = c("18", "17", "16", "15", "14"),
  `2` = c("13", "12", "11", "21", "22", "23"),
  `3` = c("24", "25", "26", "27", "28"),
  `4` = c("34", "35", "36", "37", "38"),
  `5` = c("33", "32", "31", "41", "42", "43"),
  `6` = c("44", "45", "46", "47", "48")
)

#' Whether a position holds an erupted natural tooth that CPI can examine
#'
#' @param record The tooth record.
#' @return `TRUE` when the position holds an erupted natural tooth.
#' @noRd
cpi_examinable <- function(record) {
  if (!is.list(record)) {
    return(TRUE)
  }
  selection <- json_scalar_chr(record[["toothSelection"]])
  if (is.na(selection) || identical(selection, "tooth-base")) {
    return(TRUE)
  }
  identical(selection, "milktooth")
}

#' WHO Community Periodontal Index codes, by sextant
#'
#' The worst periodontal finding in each of the six sextants, coded 0 to 4 on
#' the WHO Community Periodontal Index, read either from every tooth in the
#' sextant or from the published index teeth.
#'
#' @section The codes:
#'
#' The code is the worst finding in the sextant, so a sextant carrying both
#' calculus and a 5 mm pocket is a 3 rather than a 2.
#'
#' \describe{
#'   \item{0}{No bleeding, no calculus and no pocket of 4 mm or more.}
#'   \item{1}{Bleeding on probing.}
#'   \item{2}{Calculus.}
#'   \item{3}{A pocket of 4 to 5 mm.}
#'   \item{4}{A pocket of 6 mm or more.}
#'   \item{X}{Fewer than two examinable teeth, reported as `excluded`.}
#' }
#'
#' @section Why there is no treatment-need column:
#'
#' CPITN's name carries "of Treatment Needs", and the published index does map
#' its codes onto four treatment-need categories. That mapping is not computed
#' here, because the descriptions of it that could be read disagree with each
#' other -- one and the same secondary source gives TN 1 as "a code of 1 or
#' higher" and TN 2 as "a code of 2 or higher", which overlap, and places code
#' 3 in a sub-category of TN 2 that its own summary table does not have. The
#' mapping is four lines of code and would look authoritative. Publishing a
#' guess at a treatment recommendation under a WHO index's name is not a
#' trade-off worth making, so this function reports the index and stops. The
#' codes are returned, so a caller who holds the primary text can map them.
#'
#' @section Absent data:
#'
#' A sextant with two or more examinable teeth where nothing was probed gets
#' `code = NA`, not 0. A CPI code is read off a probed sextant; where no site
#' was probed, the examination did not happen, and 0 would report health. The
#' `sites_probed` column says which sextants those are, and `calculus` and
#' `bleeding` still report what was found, so nothing is lost: a sextant with
#' calculus recorded and no probing is known to be at least a 2 and might be a
#' 3 or a 4, and `code = NA` is the honest answer rather than either bound.
#'
#' An `excluded` sextant is a different thing from an unexamined one. Excluded
#' means the index says not to score it; `NA` with `excluded = FALSE` means the
#' index says to score it and the chart does not say how.
#'
#' Bleeding is read from the same depth-gated site table as [bop_percent()], so
#' a bleeding mark at a site carrying no probing depth is not counted. Calculus
#' is per-tooth and is read whether or not the tooth was probed.
#'
#' @section Which teeth are read, and why it changes the answer:
#'
#' `teeth = "all"` reads every tooth in the sextant. `teeth = "index"` reads
#' the ten epidemiological index teeth -- 17, 16 and 11 and 26, 27 above, 37,
#' 36 and 31 and 46, 47 below -- and `teeth = "index-under-20"` reads the six
#' recommended for populations under 20: 16, 11, 26, 36, 31, 46. The shorter
#' set drops the second molars because false pockets around erupting teeth are
#' "most frequent around mandibular and maxillary second molars" at ages 12
#' and 17 (Ainamo, Nordblad & Kallio 1984). The same paper found incomplete
#' eruption of even the first molars and upper central incisors at age 7, so
#' the six-tooth set is a recommendation for a population, not a guarantee
#' about any one 7-year-old.
#'
#' **These are not interchangeable and the gap is large.** Against a
#' full-mouth reference, index-tooth recording underestimated the prevalence
#' of moderate-to-severe periodontitis by about 20% and of severe
#' periodontitis by about 60% (Lorenzo-Erro et al. 2022). `"all"` is the
#' default because this document records full-mouth probing and because it is
#' where WHO itself moved -- the 2013 manual "introduced the full mouth
#' examination to assess probing depth (PD), while maintaining the use of six
#' sextants for the clinical attachment loss (CAL) examination". Use
#' `"index"` when the figures have to line up with a survey that used index
#' teeth, and expect them to come out lower.
#'
#' The exclusion rule counts the teeth in the sextant; the protocol decides
#' which of them is read. A sextant can therefore qualify for examination and
#' still hold no index tooth, and such a sextant returns `code = NA` with
#' `teeth_scored = 0`. Secondary descriptions of CPITN say the remaining teeth
#' are examined instead in that case, but that substitution rule could not be
#' confirmed from a source that states it, so it is not applied: falling back
#' to a different protocol without saying so would be worse than `NA`.
#'
#' Code 2 means calculus, because no plaque-retentive factor other than
#' calculus is recorded anywhere in the document.
#'
#' CPI is also known to fail in older populations for a reason this function
#' cannot fix: tooth loss excludes sextants, so the mouths with the most
#' disease history contribute the fewest scorable sextants.
#'
#' @param chart An [odontogram_chart()].
#' @param teeth Which teeth the protocol reads: `"all"` for every tooth in the
#'   sextant, `"index"` for the ten epidemiological index teeth, or
#'   `"index-under-20"` for the six recommended below age 20.
#' @param third_molars Whether third molars are in scope. `FALSE`, the index's
#'   own rule, by default. Neither index set holds a third molar, so under an
#'   index protocol this only changes which teeth count toward the
#'   sextant-exclusion threshold. The published exception -- a third molar
#'   functioning in place of a second molar is included -- is a judgment about
#'   function that the document does not record.
#' @return A data frame with one row per sextant and the columns `sextant`,
#'   `teeth_present` (the teeth the exclusion rule counted), `teeth_scored`
#'   (the teeth the protocol read), `sites_probed`, `max_pd`, `bleeding`,
#'   `calculus`, `code` and `excluded`.
#' @references
#' Ainamo J, Barmes D, Beagrie G, Cutress T, Martin J, Sardo-Infirri J (1982).
#' Development of the World Health Organization (WHO) community periodontal
#' index of treatment needs (CPITN). *International Dental Journal* 32(3),
#' 281-291.
#'
#' Ainamo J, Nordblad A, Kallio P (1984). Use of the CPITN in populations
#' under 20 years of age. *International Dental Journal* 34(4), 285-291.
#'
#' Lorenzo-Erro SM, Andrade E, Massa F, Colistro V, Asquino N, Moliterno P
#' (2022). Periodontitis prevalence and associated factors: a comparison of
#' two examination protocols. *Acta Odontologica Latinoamericana* 35(3),
#' 178-187. \doi{10.54589/aol.35/3/178}
#'
#' @seealso [bop_percent()] for whole-mouth bleeding without the sextant
#'   reduction, [cdc_aap_case()] and [perio_classification()] for case definitions that
#'   read every site, and [peri_implant_status()] for implants, which this
#'   index does not score.
#' @examples
#' chart <- read_odontogram(system.file(
#'   "extdata", "periodontal-record.json",
#'   package = "odontogram"
#' ))
#' cpi_sextants(chart)
#'
#' # The same mouth read through the ten index teeth, which is a different
#' # protocol rather than a different view of the same one.
#' cpi_sextants(chart, teeth = "index")
#' @export
cpi_sextants <- function(chart, teeth = c("all", "index", "index-under-20"),
                         third_molars = FALSE) {
  stop_if_not_chart(chart)
  teeth <- match.arg(teeth)
  stop_if_not_flag(third_molars, "third_molars")

  sites <- perio_sites_table(chart, third_molars = third_molars)

  rows <- lapply(names(.cpi_sextant_teeth), function(sextant) {
    scope <- .cpi_sextant_teeth[[sextant]]
    if (!third_molars) {
      scope <- scope[!is_third_molar(scope)]
    }
    # A position the document says nothing about holds an erupted natural
    # tooth, the same default `present_teeth()` takes: `chart$teeth[[tooth]]`
    # is NULL for an unrecorded position and `cpi_examinable()` accepts it.
    present <- Filter(function(tooth) cpi_examinable(chart$teeth[[tooth]]), scope)

    # The exclusion rule counts the teeth in the sextant; the protocol decides
    # which of them is read. Those are different questions and a sextant can
    # qualify for examination while holding no index tooth.
    scored <- if (identical(teeth, "all")) {
      present
    } else {
      intersect(present, .cpi_index_teeth[[teeth]])
    }

    in_sextant <- sites[sites$tooth %in% scored, , drop = FALSE]
    calculus <- any(vapply(scored, function(tooth) {
      record <- chart$teeth[[tooth]]
      is.list(record) && isTRUE(json_scalar_lgl(record[["calculus"]]))
    }, logical(1L)))
    bleeding <- any(in_sextant$bop)
    max_pd <- if (nrow(in_sextant) > 0L) max(in_sextant$pd) else NA_real_

    excluded <- length(present) < 2L
    code <- if (excluded || nrow(in_sextant) == 0L) {
      NA_integer_
    } else if (max_pd >= 6) {
      4L
    } else if (max_pd >= 4) {
      3L
    } else if (calculus) {
      2L
    } else if (bleeding) {
      1L
    } else {
      0L
    }

    data.frame(
      sextant = as.integer(sextant),
      teeth_present = length(present),
      teeth_scored = length(scored),
      sites_probed = nrow(in_sextant),
      max_pd = max_pd,
      bleeding = bleeding,
      calculus = calculus,
      code = code,
      excluded = excluded,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rows)
}
