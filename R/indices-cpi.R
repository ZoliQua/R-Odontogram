# The WHO Community Periodontal Index, by sextant.
#
# WHAT IS BUILT HERE AND WHAT IS DELIBERATELY NOT.
#
# The index codes are built. The *treatment need* half of CPITN is NOT, and
# that is a decision rather than an omission -- see `cpi_sextants()`.
#
# Reading the sources was the substance of this file. The 1982 paper that
# defines CPITN (Ainamo et al., Int Dent J 32:281-291, PMID 6958657) is not
# open access. The WHO manual that carries the operational protocol -- Oral
# health surveys: basic methods, 5th edition, WHO, Geneva, 2013 -- is served
# from iris.who.int behind an HTTP 403 and had to be obtained by hand; its
# section 1.5.5.3 and its Fig. 7 are cited below by number. Each rule is
# marked with where it comes from, and the rules that could NOT be sourced
# are not implemented rather than guessed:
#
#   SOURCED, and implemented:
#     - six sextants, the posterior ones distal to the canines
#     - the sextant's score is the WORST finding in it, which is what the
#       original index records (Lorenzo-Erro et al. 2022 contrast the original
#       with the Brazilian national-survey modification that reports every
#       tooth: "not only the worst situation as the original CPI index does")
#     - codes 0-4 as bleeding / calculus / 4-5 mm pocket / 6 mm or deeper
#     - third molars excluded, and no third molar appears in either index set
#     - the six sextants by tooth number. WHO 2013 s1.5.5.3 writes them out:
#       18-14, 13-23, 24-28, 38-34, 33-43 and 44-48.
#     - the substitution rule. WHO 2013 s1.5.5.3: where a sextant qualifying
#       for examination holds no index tooth, all the teeth present in that
#       sextant are examined and the highest score is recorded for it. An
#       earlier revision of this file left this out as unconfirmable. The
#       manual states it, so it is applied, and `substituted` says where.
#     - the molar pairing rule, from the same paragraph: the two molars of a
#       posterior sextant are paired for recording and a missing one gets no
#       replacement. Reading the index set by intersection already does this.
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
#       The ten are now independently confirmed: WHO 2013's Fig. 7 draws them
#       as 17/16, 11, 26/27 above and 47/46, 31, 36/37 below. Two sources
#       thirty years apart, agreeing tooth for tooth. The six-tooth set for
#       populations under 20 is NOT in the 2013 manual and rests on Ainamo
#       1984 alone.
#
#     - restricting the analysis to index teeth at all. WHO 2013's analysis
#       chapter says in as many words that an investigator comparing findings
#       with surveys where former versions of the CPI system were applied may
#       restrict the analysis to indicator teeth only. `teeth = "index"` is
#       that restriction, and it is WHO's own recommendation for the purpose,
#       not a convenience added here.
#
#   NOT SOURCED, and therefore NOT implemented:
#     - "not indicated for extraction", which qualifies the sextant-exclusion
#       rule in several descriptions. That is a treatment decision, and a
#       chart records a mouth. Same reasoning as Applegate's rules 1-4 in
#       `R/indices-occlusion.R`.
#     - the third-molar exception, "unless functioning in place of second
#       molars". Whether a third molar has taken a second molar's place is a
#       judgment about function that no field of this document carries.
#
#   RESTING ON A WEAKER SOURCE THAN THIS FILE ONCE CLAIMED:
#     - X for a sextant with fewer than two teeth. The 2013 manual does not
#       state this. It uses the phrase "qualifying for examination" exactly
#       once in the whole book, inside the substitution rule, and nowhere
#       defines what makes a sextant qualify. The two-tooth threshold is what
#       every secondary description gives and it presumably comes from an
#       earlier edition, which has not been read here. It is kept, because
#       the alternative is scoring a lone tooth as a whole sextant, but it is
#       now the one rule in this file resting on secondary sources alone.
#
#   OBSOLETE, and therefore not implemented as current practice:
#     - the treatment-need mapping. This is not a gap in the sources. WHO
#       withdrew it: the 2013 manual's introduction states that recording
#       specific dental treatment needs for individual teeth is no longer
#       recommended, and the periodontal chapter carries no TN table at all.
#       See `cpi_sextants()`.
#     - calculus as a scoring criterion. WHO withdrew that too, and gave the
#       reason: "Presence of calculus is not recorded because it is not a
#       disease per se" (2013 manual, introduction). Code 2 stays, because
#       this function implements the original index where it is a code.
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
# That floor matters less than it looks, because WHO removed the criterion
# outright in 2013 as not being a disease. A caller working to the modern
# reading can ignore code 2; a caller reproducing a pre-2013 survey cannot,
# and for them the floor stands.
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

# The ten are Ainamo, Nordblad & Kallio (1984) and WHO 2013 Fig. 7, agreeing;
# the six are Ainamo 1984 alone. Neither set holds a third molar, so under an
# index protocol `third_molars` only changes which teeth count toward the
# sextant-exclusion threshold and which are read after a substitution.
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
#' here, for two separate reasons.
#'
#' The first is that it could not be read reliably: the descriptions available
#' disagree with each other, and one and the same secondary source gives TN 1
#' as "a code of 1 or higher" and TN 2 as "a code of 2 or higher", which
#' overlap, then places code 3 in a sub-category of TN 2 that its own summary
#' table does not have.
#'
#' The second is decisive, and it came from the primary source. WHO has
#' withdrawn the mapping. The 2013 manual states that recording specific
#' dental treatment needs for individual teeth is no longer recommended, and
#' its periodontal chapter contains no treatment-need table; the only
#' treatment-urgency field in the manual is a general one, scored 0 to 3 for
#' the mouth, and is not periodontal. So a TN column would not be a
#' reconstruction of a current index but a revival of a withdrawn one.
#'
#' The codes are returned, so a caller reproducing a pre-1997 survey who holds
#' that survey's own mapping can apply it.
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
#' still hold no index tooth. WHO's rule for that case is substitution: all
#' the teeth present in the sextant are examined instead, and the highest
#' score among them is recorded as the sextant's score. That is applied here,
#' and the `substituted` column flags every sextant where it fired, because a
#' substituted sextant was read under a different rule from its neighbours and
#' a reader comparing sextants should be able to see that.
#'
#' Substitution needs a sextant that qualifies for examination, so it never
#' rescues an excluded one: a sextant with fewer than two teeth stays `X`
#' whatever those teeth are. Nor can it fire under `teeth = "all"`, where
#' every tooth counted is already a tooth read.
#'
#' The companion rule from the same paragraph is that the two molars of a
#' posterior sextant are paired for recording and a missing one gets no
#' replacement. A sextant that still holds one of its two index molars is
#' therefore read from that molar alone, not substituted.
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
#'   `calculus`, `code`, `excluded` and `substituted` (whether WHO's
#'   substitution rule supplied the scored teeth).
#' @references
#' Ainamo J, Barmes D, Beagrie G, Cutress T, Martin J, Sardo-Infirri J (1982).
#' Development of the World Health Organization (WHO) community periodontal
#' index of treatment needs (CPITN). *International Dental Journal* 32(3),
#' 281-291.
#'
#' Ainamo J, Nordblad A, Kallio P (1984). Use of the CPITN in populations
#' under 20 years of age. *International Dental Journal* 34(4), 285-291.
#'
#' World Health Organization (2013). *Oral health surveys: basic methods*,
#' 5th edition. Geneva: World Health Organization. Section 1.5.5.3 and Fig. 7.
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

    excluded <- length(present) < 2L

    # WHO 2013 s1.5.5.3: where a sextant qualifying for examination holds no
    # index tooth, every tooth present in it is examined instead. "Qualifying"
    # is the gate, so an excluded sextant is not rescued by this. Under
    # `teeth = "all"` it cannot fire -- a qualifying sextant has at least two
    # teeth and all of them are scored -- but the condition is written out
    # rather than relying on that implication.
    substituted <- !excluded && !identical(teeth, "all") && length(scored) == 0L
    if (substituted) {
      scored <- present
    }

    in_sextant <- sites[sites$tooth %in% scored, , drop = FALSE]
    calculus <- any(vapply(scored, function(tooth) {
      record <- chart$teeth[[tooth]]
      is.list(record) && isTRUE(json_scalar_lgl(record[["calculus"]]))
    }, logical(1L)))
    bleeding <- any(in_sextant$bop)
    max_pd <- if (nrow(in_sextant) > 0L) max(in_sextant$pd) else NA_real_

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
      substituted = substituted,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rows)
}
