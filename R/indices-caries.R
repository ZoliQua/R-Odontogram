# The caries indices.
#
# Each one is a published definition with a citation, and each is implemented
# against that definition rather than against a convenient reading of it. Where
# the chart cannot answer what the definition asks, the function says so instead
# of substituting something close -- the alternative is a number that looks like
# a DMFT and is not one.
#
# Two policies run through all of them.
#
# ABSENCE IS NOT ZERO. A mouth with nothing assessable gives `NA`, never 0: a
# zero DMFT is the clinical claim "caries-free", and an unexamined mouth has
# made no such claim. This is the standard silent failure of index code.
#
# THE REASON FOR A LOSS IS NOT IN THE CHART. A chart records that a tooth is
# gone, never why. Every index whose definition turns on that -- DMFT's M above
# all -- names the assumption it is making and lets the caller change it.

# The surfaces a tooth is charted on, and the ones an index counts.
#
# `subcrown` is the engine's sixth surface, under a crown margin. It is not one
# of the five anatomical surfaces a DMFS counts, so surface counts exclude it;
# a lesion there still makes the TOOTH decayed.
.caries_surfaces <- c("mesial", "occlusal", "distal", "buccal", "lingual")

#' The surfaces a tooth contributes to a surface count
#'
#' Five on a posterior tooth and four on an anterior one: the WHO surface count
#' does not include an anterior tooth's incisal edge, which is why a full
#' permanent dentition of 28 teeth has 128 surfaces and not 140.
#'
#' @param tooth An FDI tooth key.
#' @return The surface names counted on that tooth.
#' @noRd
caries_surfaces_of <- function(tooth) {
  position <- as.integer(substr(tooth, 2L, 2L))
  if (!is.na(position) && position <= 3L) {
    return(setdiff(.caries_surfaces, "occlusal"))
  }
  .caries_surfaces
}

#' Whether a tooth position is a third molar
#'
#' @param tooth An FDI tooth key.
#' @return `TRUE` for positions 8.
#' @noRd
is_third_molar <- function(tooth) {
  substr(tooth, 2L, 2L) == "8"
}

#' The teeth an index assesses, and their records
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars are in scope.
#' @return A named list of records, one per FDI position in scope, with absent
#'   records filled in as empty: a position the chart never mentions is a sound
#'   present tooth, not an unexamined one.
#' @noRd
caries_mouth <- function(chart, third_molars) {
  teeth <- fdi_teeth()
  if (!third_molars) {
    teeth <- teeth[!is_third_molar(teeth)]
  }
  stats::setNames(lapply(teeth, function(tooth) {
    record <- chart$teeth[[tooth]]
    if (is.list(record)) record else list()
  }), teeth)
}

#' A tooth's WHO caries status
#'
#' Each tooth is scored once, and the order is the definition's: a tooth that is
#' gone is M whatever else was once true of it, a tooth with any untreated
#' lesion is D even when it also carries a restoration -- recurrent caries is
#' caries -- and only a restored tooth with no lesion left is F.
#'
#' @param record A tooth record.
#' @return One of `"M"`, `"D"`, `"F"` or `"sound"`.
#' @noRd
caries_tooth_status <- function(record, cut = 0L) {
  selection <- json_scalar_chr(record[["toothSelection"]])
  if (!is.na(selection) && selection %in% c("none", "no-tooth-after-extraction")) {
    return("M")
  }
  # An implant is not a tooth, and an unerupted tooth has no surface exposed to
  # decay. WHO code 8 excludes the unerupted tooth from the index rather than
  # scoring it sound, and both are dropped from the denominator here.
  if (!is.na(selection) && selection %in% c("implant", "tooth-under-gum")) {
    return("not-assessable")
  }
  # A tooth whose only lesions fall below the cut is not D. If it also carries a
  # restoration it is F, and if it does not it is sound -- which is what WHO
  # would score it, and why the threshold has to be applied here rather than
  # subtracted from D afterwards.
  if (length(caries_lesions(record, cut)$counted) > 0L) {
    return("D")
  }
  if (length(filled_surfaces_of(record)) > 0L || has_coronal_restoration(record)) {
    return("F")
  }
  "sound"
}

#' The surfaces of a tooth carrying an untreated lesion
#'
#' @param record A tooth record.
#' @return The surface names, `subcrown` included.
#' @noRd
caries_surfaces_charted <- function(record) {
  ids <- unlist(record[["caries"]], use.names = FALSE)
  ids <- ids[is.character(ids)]
  sub("^caries-", "", ids)
}

#' The surfaces of a tooth carrying a direct restoration
#'
#' The per-surface material map is authoritative where it exists, because it can
#' hold a different material per surface; the surface list stands in for it only
#' when it does not.
#'
#' @param record A tooth record.
#' @return The surface names.
#' @noRd
filled_surfaces_of <- function(record) {
  materials <- record[["fillingSurfaceMaterials"]]
  if (is.list(materials) && length(materials) > 0L) {
    return(names(materials))
  }
  surfaces <- unlist(record[["fillingSurfaces"]], use.names = FALSE)
  surfaces[is.character(surfaces)]
}

#' Whether a tooth carries a restoration that counts as filled
#'
#' A crown, inlay or onlay is a caries restoration and makes the tooth F. A
#' veneer is not counted: it is placed for appearance far more often than for
#' caries, and the chart does not record which. A bridge PONTIC replaces a tooth
#' that is gone, so it is scored by the absence, not by the prosthesis.
#'
#' @param record A tooth record.
#' @return `TRUE` when the tooth counts as restored.
#' @noRd
has_coronal_restoration <- function(record) {
  restoration <- json_scalar_chr(record[["restorationType"]])
  !is.na(restoration) && restoration %in% c("crown", "inlay", "onlay")
}

# The diagnostic threshold.
#
# WHO scores a tooth as decayed at the CAVITATION threshold: a lesion counts
# once there is an unmistakable cavity, undermined enamel, or a detectably
# softened floor or wall. The stages before that are excluded deliberately,
# because they cannot be identified reliably in the field conditions a survey
# runs in. The chart, by contrast, records the ICDAS II scale, whose entire
# purpose is to capture those earlier stages -- so a chart and a WHO survey do
# not mean the same thing by "decayed", and the difference is not small.
#
# The cut is therefore an argument, like DMFT's `missing`, and for the same
# reason: the chart cannot answer it, so the caller must, and the answer must be
# visible in the result.

.caries_thresholds <- c(any = 0L, cavitated = 3L, dentine = 4L)

#' Resolve a diagnostic threshold to an ICDAS cut
#'
#' @param threshold A name from `.caries_thresholds` or an integer 0-6.
#' @return The minimum ICDAS score a primary lesion must reach to count.
#' @noRd
caries_threshold_cut <- function(threshold) {
  if (is.numeric(threshold)) {
    if (length(threshold) != 1L || !is.finite(threshold) ||
      threshold != trunc(threshold) || threshold < 0 || threshold > 6) {
      stop("A numeric `threshold` must be one whole ICDAS score, 0 to 6.", call. = FALSE)
    }
    return(as.integer(threshold))
  }
  if (!is.character(threshold) || length(threshold) != 1L ||
    !threshold %in% names(.caries_thresholds)) {
    stop(
      "`threshold` must be one of ",
      paste(sprintf("\"%s\"", names(.caries_thresholds)), collapse = ", "),
      ", or an ICDAS score 0 to 6.",
      call. = FALSE
    )
  }
  unname(.caries_thresholds[[threshold]])
}

#' The charted lesions of a tooth, split by what the threshold can say about them
#'
#' Three of the four groups count as decayed, and they are kept apart because
#' they are known to different degrees.
#'
#' `recurrent` is a lesion on a FILLED surface. There the stored severity is a
#' CARS activity grade, not an ICDAS depth -- the schema says so in as many
#' words -- so a depth threshold cannot be applied to it. An examiner recorded
#' recurrent caries under a restoration, which is caries, so it counts.
#'
#' `unscored` is a lesion with no severity recorded at all. It is NOT an ICDAS
#' 0: ICDAS 0 is a sound surface, and this one was charted as carious. The
#' threshold has nothing to act on, so the lesion counts and the count is
#' reported, because a mouth whose lesions are all unscored gets the same number
#' at every threshold and the caller has to be able to see that.
#'
#' `below` is the only group that does not count: scored, primary, and under the
#' cut.
#'
#' @param record A tooth record.
#' @param cut The minimum ICDAS score a scored primary lesion must reach.
#' @return A list of surface-name vectors: `counted`, `below`, `unscored`,
#'   `recurrent`.
#' @noRd
caries_lesions <- function(record, cut) {
  charted <- caries_surfaces_charted(record)
  empty <- list(
    counted = character(), below = character(),
    unscored = character(), recurrent = character()
  )
  if (length(charted) == 0L) {
    return(empty)
  }

  severity <- record[["cariesSeverity"]]
  recurrent <- intersect(charted, filled_surfaces_of(record))
  primary <- setdiff(charted, recurrent)

  scores <- vapply(primary, function(surface) {
    score <- json_scalar_num(if (is.list(severity)) severity[[surface]] else NULL)
    if (!is.finite(score) || score < 0 || score > 6 || score != trunc(score)) {
      return(NA_integer_)
    }
    as.integer(score)
  }, integer(1L), USE.NAMES = FALSE)

  unscored <- primary[is.na(scores)]
  below <- primary[!is.na(scores) & scores < cut]
  meets <- primary[!is.na(scores) & scores >= cut]

  list(
    counted = c(meets, unscored, recurrent),
    below = below,
    unscored = unscored,
    recurrent = recurrent
  )
}

#' Whether a tooth is decayed only on the strength of unscored lesions
#'
#' The flag behind `D_unscored`. True when the tooth counts as decayed but every
#' lesion that made it so had no severity recorded -- so the threshold did not
#' actually decide this tooth, and a different threshold would not change it.
#'
#' A recurrent lesion is decisive on its own, so a tooth carrying one is not
#' uncertain in this sense.
#'
#' @param record A tooth record.
#' @param cut The minimum ICDAS score a scored primary lesion must reach.
#' @return `TRUE` or `FALSE`.
#' @noRd
caries_decay_is_unscored <- function(record, cut) {
  lesions <- caries_lesions(record, cut)
  length(lesions$counted) > 0L &&
    length(lesions$recurrent) == 0L &&
    length(setdiff(lesions$counted, lesions$unscored)) == 0L
}

#' DMFT -- decayed, missing and filled teeth
#'
#' The caries experience of a mouth, counted in teeth (Klein & Palmer 1938; WHO
#' *Oral Health Surveys: Basic Methods*, 5th edition, 2013). Each tooth is
#' counted once: decayed takes precedence over filled, so a tooth with recurrent
#' caries under a restoration is D and not F.
#'
#' @section The M in DMFT:
#' DMFT's M is *missing due to caries*, and a chart records that a tooth is gone
#' but never why. `missing = "caries"` -- the default, and the assumption every
#' WHO child survey makes -- counts every absent tooth as M. That assumption
#' grows less safe with age, because periodontal and traumatic loss accumulate,
#' so `missing = "exclude"` drops absent teeth from the mouth entirely and
#' reports DFT over the teeth that are there. Neither is derivable from the
#' chart; the point of the argument is that the choice is the caller's and is
#' recorded in the result.
#'
#' Implants are never counted as teeth, under either policy: an implant is not a
#' tooth, and the tooth it replaced is counted by its own absence. An unerupted
#' tooth is dropped too: it has no surface exposed to decay, and WHO code 8
#' excludes it from the index rather than scoring it sound.
#'
#' @section The D in DMFT, and why it has a threshold:
#' WHO scores a tooth as decayed at the **cavitation threshold**: there must be
#' an unmistakable cavity, undermined enamel, or a detectably softened floor or
#' wall. The stages before that are excluded on purpose, because they cannot be
#' identified reliably in the field conditions a survey runs in.
#'
#' The chart records the ICDAS II scale, whose whole purpose is to capture those
#' earlier stages. So a chart and a WHO survey do not mean the same thing by
#' "decayed", and the gap is not small: a mouth whose every lesion is an initial
#' enamel change scores a DMFT of 4 if each charted lesion is counted, and 0
#' under WHO's own criterion. Both are defensible numbers; only one of them is a
#' WHO DMFT, and nothing in the chart says which the caller wants.
#'
#' `threshold` is therefore an argument, exactly like `missing`:
#' * `"cavitated"` (the default) counts a lesion from ICDAS 3 -- localised
#'   enamel breakdown, the first cavitated code.
#' * `"dentine"` counts from ICDAS 4, where dentine is involved.
#' * `"any"` counts every charted lesion, whatever its score.
#'
#' WHO's wording sits between the first two -- "undermined enamel" and "softened
#' floor or wall" read as dentine, "unmistakable cavity" as enamel breakdown --
#' and the literature maps it both ways. This package does not pretend the
#' question is settled by naming one of them `"who"`.
#'
#' @section Two lesions the threshold cannot judge:
#' Both count as decayed, and both are reported so the number is auditable.
#'
#' A lesion with **no severity recorded** is not an ICDAS 0: ICDAS 0 is a sound
#' surface, and this one was charted as carious. The threshold has nothing to
#' act on, so the lesion counts, and `D_unscored` reports how many teeth are
#' decayed on that basis alone. When it equals `D`, every threshold gives the
#' same answer and the choice did nothing -- which the caller has to be able to
#' see, because it is the difference between a WHO-comparable number and a
#' coincidence.
#'
#' A lesion on a **filled surface** is recurrent caries, and there the stored
#' severity is a CARS activity grade rather than an ICDAS depth -- the published
#' schema says so in as many words. A depth threshold cannot be applied to an
#' activity score, so a recurrent lesion counts at every threshold. An examiner
#' recorded caries under a restoration; that is caries.
#'
#' @section Absent data:
#' A mouth with no assessable tooth gives `NA`, not 0. A DMFT of 0 is the
#' clinical claim "caries-free", which an unexamined mouth has not made.
#'
#' @param chart An [odontogram_chart()].
#' @param missing How to treat a tooth that is gone: `"caries"` counts it as M,
#'   `"exclude"` removes it from the mouth. See above.
#' @param threshold The diagnostic threshold a lesion must reach to count as
#'   decayed: `"cavitated"` (ICDAS 3 and up), `"dentine"` (ICDAS 4 and up),
#'   `"any"`, or a whole ICDAS score 0-6 for an explicit cut. See above.
#' @param third_molars Whether to count third molars. Many surveys exclude them,
#'   making the full dentition 28 teeth rather than 32.
#'
#' @return A named numeric vector: `D`, `M`, `F`, `DMFT` (their sum),
#'   `n_teeth`, the number of tooth positions the index was computed over, and
#'   `D_unscored`, how many of the D teeth were counted on the strength of a
#'   lesion with no severity score.
#'
#' @references
#' Klein H, Palmer CE, Knutson JW (1938). Studies on dental caries: I. Dental
#' status and dental needs of elementary school children. *Public Health
#' Reports* 53(19), 751-765. \doi{10.2307/4582532}
#'
#' World Health Organization (2013). *Oral Health Surveys: Basic Methods*, 5th
#' edition. Geneva: WHO.
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"caries":["caries-occlusal"]},
#'      "26":{"fillingSurfaces":["occlusal"],"fillingMaterial":"composite"},
#'      "36":{"toothSelection":"no-tooth-after-extraction"}}}'
#' )
#' dmft(chart)
#' dmft(chart, missing = "exclude")
#'
#' # The same mouth, charted with initial enamel lesions rather than cavities.
#' initial <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"caries":["caries-occlusal"],"cariesSeverity":{"occlusal":2}}}}'
#' )
#' dmft(initial)[["DMFT"]]                     # 0 -- WHO would score this sound
#' dmft(initial, threshold = "any")[["DMFT"]]  # 1 -- every charted lesion
#'
#' @seealso [dmfs()] for the surface count, [care_index()] for the share of
#'   caries experience that has been treated.
#' @export
dmft <- function(chart, missing = c("caries", "exclude"),
                 threshold = c("cavitated", "any", "dentine"), third_molars = TRUE) {
  stop_if_not_chart(chart)
  missing <- match.arg(missing)
  if (is.character(threshold)) threshold <- match.arg(threshold)
  cut <- caries_threshold_cut(threshold)

  mouth <- caries_mouth(chart, third_molars)
  statuses <- vapply(mouth, caries_tooth_status, character(1L), cut = cut)
  unscored <- vapply(mouth, caries_decay_is_unscored, logical(1L), cut = cut)

  keep <- statuses != "not-assessable"
  statuses <- statuses[keep]
  unscored <- unscored[keep]
  if (identical(missing, "exclude")) {
    keep <- statuses != "M"
    statuses <- statuses[keep]
    unscored <- unscored[keep]
  }
  if (length(statuses) == 0L) {
    return(c(
      D = NA_real_, M = NA_real_, F = NA_real_, DMFT = NA_real_,
      n_teeth = 0, D_unscored = NA_real_
    ))
  }
  # Doubles, not the integers `sum()` of a logical gives: the empty-mouth
  # branch above returns NA_real_, and a function whose type depends on which
  # branch it took is a trap for anything that binds its results together.
  counts <- c(
    D = as.numeric(sum(statuses == "D")),
    M = as.numeric(sum(statuses == "M")),
    F = as.numeric(sum(statuses == "F"))
  )
  c(
    counts,
    DMFT = unname(sum(counts)),
    n_teeth = as.numeric(length(statuses)),
    D_unscored = as.numeric(sum(unscored & statuses == "D"))
  )
}

#' DMFS -- decayed, missing and filled surfaces
#'
#' The same caries experience counted in surfaces rather than teeth, which
#' separates a mouth with one small lesion from a mouth with five (Klein &
#' Palmer 1938; WHO 2013). A missing tooth contributes all of its surfaces.
#'
#' Five surfaces are counted on a posterior tooth and four on an anterior one:
#' the WHO count does not include an anterior tooth's incisal edge. The engine's
#' sixth surface, `subcrown`, is a position under a crown margin rather than an
#' anatomical surface, so it is not counted here -- though a lesion there still
#' makes the tooth decayed in [dmft()].
#'
#' A surface that is both filled and carious counts once, as decayed: recurrent
#' caries is caries.
#'
#' The diagnostic threshold works exactly as in [dmft()], and applies per
#' surface here rather than per tooth.
#'
#' @inheritSection dmft The M in DMFT
#' @inheritSection dmft The D in DMFT, and why it has a threshold
#' @inheritSection dmft Two lesions the threshold cannot judge
#' @inheritSection dmft Absent data
#'
#' @inheritParams dmft
#'
#' @return A named numeric vector: `D`, `M`, `F`, `DMFS`, `n_surfaces`, and
#'   `D_unscored`, how many of the decayed surfaces had no severity score.
#'
#' @references
#' Klein H, Palmer CE, Knutson JW (1938). Studies on dental caries: I. Dental
#' status and dental needs of elementary school children. *Public Health
#' Reports* 53(19), 751-765. \doi{10.2307/4582532}
#'
#' World Health Organization (2013). *Oral Health Surveys: Basic Methods*, 5th
#' edition. Geneva: WHO.
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"caries":["caries-occlusal","caries-mesial"]},
#'      "36":{"toothSelection":"no-tooth-after-extraction"}}}'
#' )
#' dmfs(chart)
#'
#' @seealso [dmft()] for the tooth count.
#' @export
dmfs <- function(chart, missing = c("caries", "exclude"),
                 threshold = c("cavitated", "any", "dentine"), third_molars = TRUE) {
  stop_if_not_chart(chart)
  missing <- match.arg(missing)
  if (is.character(threshold)) threshold <- match.arg(threshold)
  cut <- caries_threshold_cut(threshold)

  mouth <- caries_mouth(chart, third_molars)
  decayed <- 0
  gone <- 0
  filled <- 0
  assessed <- 0
  unscored <- 0

  for (tooth in names(mouth)) {
    record <- mouth[[tooth]]
    status <- caries_tooth_status(record, cut)
    if (identical(status, "not-assessable")) next
    surfaces <- caries_surfaces_of(tooth)

    if (identical(status, "M")) {
      if (identical(missing, "exclude")) next
      gone <- gone + length(surfaces)
      assessed <- assessed + length(surfaces)
      next
    }
    assessed <- assessed + length(surfaces)

    lesions <- caries_lesions(record, cut)
    carious <- intersect(surfaces, lesions$counted)
    decayed <- decayed + length(carious)
    unscored <- unscored + length(intersect(surfaces, lesions$unscored))
    # A crown covers every surface of the tooth it restores, which is what makes
    # it a restoration of the tooth rather than of a surface.
    restored <- if (has_coronal_restoration(record)) {
      surfaces
    } else {
      intersect(surfaces, filled_surfaces_of(record))
    }
    filled <- filled + length(setdiff(restored, carious))
  }

  if (assessed == 0) {
    return(c(
      D = NA_real_, M = NA_real_, F = NA_real_, DMFS = NA_real_,
      n_surfaces = 0, D_unscored = NA_real_
    ))
  }
  c(
    D = decayed, M = gone, F = filled,
    DMFS = decayed + gone + filled, n_surfaces = assessed,
    D_unscored = unscored
  )
}

#' The Significant Caries Index
#'
#' The mean DMFT of the third of a population with the highest caries experience
#' (Bratthall 2000). It exists because a population mean DMFT falls as caries
#' becomes concentrated in a minority, and a falling mean then describes a group
#' whose burden has not changed. The SiC is that group's mean.
#'
#' This is the one index here that is a property of a POPULATION rather than of
#' a mouth, so it takes the DMFT values, not a chart.
#'
#' @param dmft_values The DMFT of each individual, as a numeric vector. `NA`
#'   values are a mouth with nothing assessable and are removed before ranking;
#'   with fewer than three values left the index is `NA`, since a third of a
#'   population smaller than three is not a group.
#'
#' @return The mean DMFT of the highest third, as a single number, with the
#'   number of individuals it was computed over as a `n` attribute.
#'
#' @references
#' Bratthall D (2000). Introducing the Significant Caries Index together with a
#' proposal for a new global oral health goal for 12-year-olds. *International
#' Dental Journal* 50(6), 378-384. \doi{10.1111/j.1875-595X.2000.tb00572.x}
#'
#' @examples
#' # A population whose mean DMFT is low because most of it is caries-free.
#' population <- c(rep(0, 20), 1, 2, 3, 5, 6, 7, 8, 9, 11, 12)
#' mean(population)
#' sic_index(population)
#'
#' @export
sic_index <- function(dmft_values) {
  if (!is.numeric(dmft_values)) {
    stop("`dmft_values` must be a numeric vector of DMFT values.", call. = FALSE)
  }
  values <- dmft_values[!is.na(dmft_values)]
  if (length(values) < 3L) {
    return(structure(NA_real_, n = length(values)))
  }
  # One third of the population, rounded up: with 10 individuals the highest
  # third is 4 people, not 3.3.
  take <- as.integer(ceiling(length(values) / 3))
  highest <- sort(values, decreasing = TRUE)[seq_len(take)]
  structure(mean(highest), n = take)
}

#' The Care Index and the Restorative Index
#'
#' Two ways of asking how much of a mouth's caries experience has been treated
#' (WHO 2013). The **Care Index** is F as a share of the whole DMFT, so a
#' missing tooth counts against it: extraction is not care. The **Restorative
#' Index** is F as a share of D plus F, which leaves missing teeth out
#' altogether and describes only the teeth still there.
#'
#' Both are percentages, and both are `NA` when their denominator is zero: a
#' mouth with no caries experience has not been treated well, it has simply
#' nothing to report.
#'
#' @inheritParams dmft
#'
#' @return A named numeric vector: `care_index` and `restorative_index`, both
#'   percentages, with the `D`, `M` and `F` they were computed from.
#'
#' @references
#' World Health Organization (2013). *Oral Health Surveys: Basic Methods*, 5th
#' edition. Geneva: WHO.
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"caries":["caries-occlusal"]},
#'      "26":{"fillingSurfaces":["occlusal"],"fillingMaterial":"composite"},
#'      "36":{"toothSelection":"no-tooth-after-extraction"}}}'
#' )
#' care_index(chart)
#'
#' @seealso [dmft()], which both are computed from.
#' @export
care_index <- function(chart, threshold = c("cavitated", "any", "dentine"),
                       third_molars = TRUE) {
  if (is.character(threshold)) threshold <- match.arg(threshold)
  counts <- dmft(chart, missing = "caries", threshold = threshold, third_molars = third_molars)
  d <- unname(counts[["D"]])
  m <- unname(counts[["M"]])
  f <- unname(counts[["F"]])
  total <- unname(counts[["DMFT"]])
  c(
    care_index = if (is.na(total) || total == 0) NA_real_ else f / total * 100,
    restorative_index = if (is.na(d) || d + f == 0) NA_real_ else f / (d + f) * 100,
    D = d, M = m, F = f
  )
}

#' The unmet treatment need of a mouth
#'
#' The teeth and surfaces carrying an untreated lesion, which is what a survey
#' reports as treatment need (WHO 2013). It is the D of [dmft()] and [dmfs()],
#' named for what it is used for, together with the share of the dentition it
#' affects.
#'
#' This counts CARIES only. A tooth needing treatment for a periodontal or
#' endodontic reason is not here: those are different diagnoses with different
#' thresholds, and rolling them into one number would make it mean nothing in
#' particular. For an endodontic or periodontal need, read [odontogram_diagnoses()]
#' and [perio_classification()].
#'
#' It inherits [dmft()]'s diagnostic threshold, and the default matters more
#' here than anywhere: treatment need is what a survey converts into a budget,
#' and an initial enamel lesion is a lesion to monitor, not a cavity to fill.
#' Counting every charted lesion would turn a recall list into a drilling list.
#'
#' @inheritParams dmft
#'
#' @return A named numeric vector: `teeth`, `surfaces`, `percent_of_teeth`,
#'   the share of assessable teeth affected, and `teeth_unscored`, how many of
#'   the affected teeth rest on a lesion with no severity score.
#'
#' @references
#' World Health Organization (2013). *Oral Health Surveys: Basic Methods*, 5th
#' edition. Geneva: WHO.
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{"16":{"caries":["caries-occlusal"]}}}'
#' )
#' treatment_need(chart)
#'
#' @export
treatment_need <- function(chart, threshold = c("cavitated", "any", "dentine"),
                           third_molars = TRUE) {
  if (is.character(threshold)) threshold <- match.arg(threshold)
  teeth <- dmft(chart, missing = "caries", threshold = threshold, third_molars = third_molars)
  surfaces <- dmfs(chart, missing = "caries", threshold = threshold, third_molars = third_molars)
  n <- unname(teeth[["n_teeth"]])
  c(
    teeth = unname(teeth[["D"]]),
    surfaces = unname(surfaces[["D"]]),
    percent_of_teeth = if (is.na(n) || n == 0) NA_real_ else unname(teeth[["D"]]) / n * 100,
    teeth_unscored = unname(teeth[["D_unscored"]])
  )
}

#' The distribution of ICDAS II severity scores
#'
#' How the mouth's carious surfaces are spread across the ICDAS II scale (Ismail
#' et al. 2007), which a single D count cannot show: six surfaces with a first
#' visual change in enamel and six with frank cavitation are the same D and very
#' different mouths.
#'
#' @section Two scales, one number:
#' The chart stores ONE 0-6 severity per surface, and what it means depends on
#' the surface: on an unfilled surface it is an ICDAS II depth, and on a filled
#' one it is a CARS activity grade for a recurrent lesion. They are different
#' scales and are counted separately here. Pooling them -- which a reader that
#' only saw the numbers would do -- would mix a lesion's depth with another
#' lesion's activity.
#'
#' A carious surface with no score at all is counted under `unscored`. It is not
#' a 0: ICDAS 0 is a sound surface, which this one is not.
#'
#' @inheritParams dmft
#'
#' @return A data frame with one row per score and the columns `score`,
#'   `icdas`, the count of primary lesions at that depth, and `cars`, the count
#'   of recurrent lesions at that activity grade; with a final `unscored` row.
#'
#' @references
#' Ismail AI, Sohn W, Tellez M, Amaya A, Sen A, Hasson H, Pitts NB (2007). The
#' International Caries Detection and Assessment System (ICDAS): an integrated
#' system for measuring dental caries. *Community Dentistry and Oral
#' Epidemiology* 35(3), 170-178. \doi{10.1111/j.1600-0528.2007.00347.x}
#'
#' Pitts NB, Ekstrand KR (2013). International Caries Detection and Assessment
#' System (ICDAS) and its International Caries Classification and Management
#' System (ICCMS) - methods for staging of the caries process and enabling
#' clinicians to manage caries. *Community Dentistry and Oral Epidemiology*
#' 41(1), e41-e52. \doi{10.1111/cdoe.12025}
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"caries":["caries-occlusal"],"cariesSeverity":{"occlusal":2}},
#'      "26":{"caries":["caries-mesial"],"cariesSeverity":{"mesial":5}}}}'
#' )
#' icdas_distribution(chart)
#'
#' @export
icdas_distribution <- function(chart, third_molars = TRUE) {
  stop_if_not_chart(chart)
  icdas <- integer(7L)
  cars <- integer(7L)
  unscored <- 0L

  for (record in caries_mouth(chart, third_molars)) {
    if (identical(caries_tooth_status(record), "not-assessable")) next
    severity <- record[["cariesSeverity"]]
    filled <- filled_surfaces_of(record)
    for (surface in caries_surfaces_charted(record)) {
      score <- json_scalar_num(if (is.list(severity)) severity[[surface]] else NULL)
      if (!is.finite(score) || score < 0 || score > 6 || score != trunc(score)) {
        unscored <- unscored + 1L
        next
      }
      slot <- as.integer(score) + 1L
      if (surface %in% filled) {
        cars[[slot]] <- cars[[slot]] + 1L
      } else {
        icdas[[slot]] <- icdas[[slot]] + 1L
      }
    }
  }

  data.frame(
    score = c(as.character(0:6), "unscored"),
    icdas = c(icdas, unscored),
    cars = c(cars, 0L),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

#' The Root Caries Index
#'
#' Root caries as a share of the root surfaces that are exposed to it (Katz
#' 1980). The denominator is the point of the index: a root surface still
#' covered by gingiva cannot decay, so counting it would make a mouth with
#' little recession look healthier than one with a lot.
#'
#' Recession is read from the chart's periodontal record: a tooth counts as
#' exposed when any of its six sites has a gingival margin apical to the CEJ.
#'
#' @section What this index cannot include:
#' Katz's numerator is root surfaces *decayed or filled*. The chart records a
#' restoration per surface but not whether it is on the root, so a filled root
#' surface is indistinguishable here from a filled crown surface and the filled
#' half of the numerator cannot be computed. The value returned is therefore
#' Katz's index with the F term structurally zero -- a **lower bound** on the
#' true RCI, and the gap grows with how much root caries has been treated.
#'
#' @param chart An [odontogram_chart()].
#'
#' @return A named numeric vector: `rci` as a percentage, `decayed` and
#'   `exposed`, the counts behind it. `NA` when no tooth has recession, which is
#'   not an index of 0 -- there was nothing at risk to report on.
#'
#' @references
#' Katz RV (1980). Assessing root caries in populations: the evolution of the
#' Root Caries Index. *Journal of Public Health Dentistry* 40(1), 7-16.
#' \doi{10.1111/j.1752-7325.1980.tb01844.x}
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"rootCaries":"active","perio":{"pd":{"B":3},"gm":{"B":3}}},
#'      "26":{"perio":{"pd":{"B":3},"gm":{"B":2}}},
#'      "36":{"perio":{"pd":{"B":3}}}}}'
#' )
#' root_caries_index(chart)
#'
#' @export
root_caries_index <- function(chart) {
  stop_if_not_chart(chart)
  exposed <- 0L
  decayed <- 0L

  for (tooth in names(chart$teeth)) {
    record <- chart$teeth[[tooth]]
    if (!is.list(record)) next
    if (!identical(caries_tooth_status(record), "sound") &&
      caries_tooth_status(record) %in% c("M", "not-assessable")) {
      next
    }

    gm <- if (is.list(record[["perio"]])) record[["perio"]][["gm"]] else NULL
    margins <- if (is.list(gm)) vapply(gm, json_scalar_num, numeric(1L)) else numeric(0L)
    if (!any(is.finite(margins) & margins > 0)) next

    exposed <- exposed + 1L
    root <- json_scalar_chr(record[["rootCaries"]])
    if (!is.na(root) && root %in% c("active", "active-cavitated", "arrested")) {
      decayed <- decayed + 1L
    }
  }

  c(
    rci = if (exposed == 0L) NA_real_ else decayed / exposed * 100,
    decayed = decayed,
    exposed = exposed
  )
}
