# Occlusal function and partial edentulism.
#
# These four read nothing but which teeth are there -- no probing, no severity,
# no grading -- and that is exactly why they are easy to get subtly wrong. Each
# one needs its OWN definition of "present", and the definitions genuinely
# disagree with each other:
#
#   * Eichner's support zones count "occlusal contacts of the existing natural
#     teeth OR FIXED PROSTHESES", so a bridge pontic supports a zone.
#   * The 20-tooth functional-dentition criterion is explicitly "without
#     prosthesis" -- it counts natural teeth and nothing else.
#   * Kayser's occlusal units are pairs of occluding natural teeth, and a molar
#     pair is worth TWO of them, not one.
#   * Kennedy classifies the EDENTULOUS arch, so a position is edentulous
#     whatever now stands in it.
#
# Collapsing those into one shared `present_teeth()` would make three of the
# four quietly wrong, so each states its own and says so. The package's
# periodontal presence rule is a fifth definition again -- there an extraction
# socket and an unerupted tooth are PRESENT positions, because the 2017
# extent denominator says so -- and none of these may use it.
#
# WHAT THE CHART CANNOT SAY. It records no occlusal contact. `contactMesial`
# and `contactDistal` are PROXIMAL contacts, between neighbours in the same
# arch, not contact with the antagonist. So every "occluding pair" below is
# positional: an upper and a lower tooth in the same region, which is the
# operational definition epidemiology uses and is not the same as a verified
# contact. A tooth that has over-erupted past its antagonist counts here and
# would not clinically.

# The arches, distal to distal, in anatomical order.
.upper_arch <- c(
  "18", "17", "16", "15", "14", "13", "12", "11",
  "21", "22", "23", "24", "25", "26", "27", "28"
)
.lower_arch <- c(
  "48", "47", "46", "45", "44", "43", "42", "41",
  "31", "32", "33", "34", "35", "36", "37", "38"
)

# Eichner's four occlusal support zones: a premolar and a molar region either
# side. Third molars are deliberately absent -- see `eichner_index()`.
.support_zones <- list(
  right_premolar = list(upper = c("14", "15"), lower = c("44", "45")),
  right_molar    = list(upper = c("16", "17"), lower = c("46", "47")),
  left_premolar  = list(upper = c("24", "25"), lower = c("34", "35")),
  left_molar     = list(upper = c("26", "27"), lower = c("36", "37"))
)

# Kayser's occluding pairs and their weights: a premolar pair is one occlusal
# unit, a molar pair is two.
.occlusal_pairs <- list(
  list(upper = "14", lower = "44", units = 1L),
  list(upper = "15", lower = "45", units = 1L),
  list(upper = "16", lower = "46", units = 2L),
  list(upper = "17", lower = "47", units = 2L),
  list(upper = "18", lower = "48", units = 2L),
  list(upper = "24", lower = "34", units = 1L),
  list(upper = "25", lower = "35", units = 1L),
  list(upper = "26", lower = "36", units = 2L),
  list(upper = "27", lower = "37", units = 2L),
  list(upper = "28", lower = "38", units = 2L)
)

#' What a tooth position contributes to occlusion
#'
#' Four outcomes, because three of them are not the same kind of nothing.
#'
#' `natural` is an erupted natural tooth, permanent or deciduous.
#'
#' `prosthetic` is a FIXED replacement standing where a natural tooth was: an
#' implant carrying a crown or a bridge unit, or a bridge pontic (which the
#' engine charts as `toothSelection` `none` with a `bridge` restoration). A bare
#' implant, or one carrying a healing abutment, is NOT prosthetic support -- it
#' is not loaded and does not occlude. Neither is a removable denture: Eichner's
#' definition says fixed prostheses, and a denture is not one.
#'
#' `unerupted` is a tooth under the gum. It exists and will erupt, but it meets
#' no antagonist today, so it supports nothing.
#'
#' `absent` is everything else.
#'
#' @param record A tooth record.
#' @return One of `"natural"`, `"prosthetic"`, `"unerupted"`, `"absent"`.
#' @noRd
occlusal_role <- function(record) {
  if (!is.list(record)) {
    return("natural")
  }
  selection <- json_scalar_chr(record[["toothSelection"]])
  restoration <- json_scalar_chr(record[["restorationType"]])
  fixed <- !is.na(restoration) && restoration %in% c("crown", "bridge")

  # A position the chart never mentions is a sound, present, natural tooth --
  # the same reading every other index in this package takes.
  if (is.na(selection) || identical(selection, "tooth-base")) {
    return("natural")
  }
  switch(selection,
    "milktooth" = "natural",
    "tooth-under-gum" = "unerupted",
    "implant" = if (fixed) "prosthetic" else "absent",
    "none" = if (fixed) "prosthetic" else "absent",
    "no-tooth-after-extraction" = "absent",
    "absent"
  )
}

#' The occlusal role of every position in a chart
#'
#' @param chart An [odontogram_chart()].
#' @return A named character vector over all 32 FDI positions.
#' @noRd
occlusal_roles <- function(chart) {
  teeth <- c(.upper_arch, .lower_arch)
  stats::setNames(
    vapply(teeth, function(tooth) occlusal_role(chart$teeth[[tooth]]), character(1L)),
    teeth
  )
}

#' Whether a position counts as occluding, under a given policy
#'
#' @param roles The vector from `occlusal_roles()`.
#' @param teeth Positions to test.
#' @param prostheses Whether fixed prosthetic units count.
#' @return A logical vector.
#' @noRd
occludes <- function(roles, teeth, prostheses) {
  role <- roles[teeth]
  role %in% if (prostheses) c("natural", "prosthetic") else "natural"
}

#' The Eichner index of occlusal support
#'
#' How much posterior occlusal support a mouth still has, in the classification
#' prosthodontics and gerodontology actually use (Eichner 1955). It counts
#' **support zones**: the premolar and molar region on each side, four in all. A
#' zone supports the bite when the upper and the lower region both still have a
#' tooth in them.
#'
#' @section Why this is not a tooth count:
#' Twenty teeth all in the upper arch support nothing. The Eichner index asks
#' where the teeth are rather than how many, which is why it predicts
#' masticatory ability and a tooth count does not. A mouth can lose eight teeth
#' and stay in group A, or lose four and fall to C.
#'
#' @section Fixed prostheses count, and that is the original's choice:
#' Eichner's definition is occlusal contact of existing natural teeth **or fixed
#' prostheses**, so an implant crown or a bridge pontic supports its zone. A
#' removable denture does not, and neither does a bare implant or one carrying a
#' healing abutment -- it is not loaded and meets no antagonist. Pass
#' `prostheses = FALSE` for natural support only, which is a different question
#' and a different number.
#'
#' Note the contrast with [functional_dentition()], whose 20-tooth criterion is
#' explicitly *without* prosthesis. The two disagree by design.
#'
#' @section What the chart cannot say:
#' Occlusal contact is not recorded anywhere in the document --
#' `contactMesial` and `contactDistal` are proximal contacts between neighbours,
#' not contact with the antagonist. A zone is therefore scored as supported when
#' both regions still hold a tooth, which is the operational definition
#' epidemiology uses and is not a verified contact. An over-erupted tooth with
#' no functional antagonist is counted here and would not be clinically.
#'
#' @param chart An [odontogram_chart()].
#' @param prostheses Whether fixed prosthetic units support a zone. `TRUE`
#'   follows Eichner's own definition.
#' @param third_molars Whether third molars may support the molar zones. The
#'   default `FALSE` follows the usual epidemiological practice; Eichner's 1955
#'   original could not be consulted on this point, so it is an argument rather
#'   than an assumption.
#'
#' @return A list: `group` (`"A"`, `"B"` or `"C"`), `class` (`"A1"` to `"C3"`),
#'   `zones`, the number of supported support zones, `supported`, which ones they
#'   are, and `anterior_contact`, whether any upper and lower anterior teeth are
#'   both present.
#'
#' @references
#' Eichner K (1955). Über eine Gruppeneinteilung des Lückengebisses für die
#' Prothetik. *Deutsche Zahnärztliche Zeitschrift* 10, 1831-1834.
#'
#' @examples
#' chart <- read_odontogram(
#'   system.file("extdata", "restored-mouth.json", package = "odontogram")
#' )
#' eichner_index(chart)
#'
#' @seealso [occlusal_units()] for Kayser's weighted count of the same support,
#'   [functional_dentition()] for the tooth count.
#' @export
eichner_index <- function(chart, prostheses = TRUE, third_molars = FALSE) {
  stop_if_not_chart(chart)
  stop_if_not_flag(prostheses, "prostheses")
  stop_if_not_flag(third_molars, "third_molars")

  roles <- occlusal_roles(chart)
  zones <- .support_zones
  if (third_molars) {
    zones$right_molar$upper <- c(zones$right_molar$upper, "18")
    zones$right_molar$lower <- c(zones$right_molar$lower, "48")
    zones$left_molar$upper <- c(zones$left_molar$upper, "28")
    zones$left_molar$lower <- c(zones$left_molar$lower, "38")
  }

  supported <- names(zones)[vapply(zones, function(zone) {
    any(occludes(roles, zone$upper, prostheses)) &&
      any(occludes(roles, zone$lower, prostheses))
  }, logical(1L))]
  n <- length(supported)

  scope <- if (third_molars) {
    c(.upper_arch, .lower_arch)
  } else {
    c(.upper_arch, .lower_arch)[!is_third_molar(c(.upper_arch, .lower_arch))]
  }
  upper <- intersect(scope, .upper_arch)
  lower <- intersect(scope, .lower_arch)

  anterior <- function(teeth) teeth[as.integer(substr(teeth, 2L, 2L)) <= 3L]
  anterior_contact <- any(occludes(roles, anterior(upper), prostheses)) &&
    any(occludes(roles, anterior(lower), prostheses))

  # Group A is four zones, and its three classes are about where teeth have been
  # LOST, not where support remains: a mouth can hold all four zones and still
  # have lost teeth in both arches.
  lost_upper <- any(roles[upper] != "natural")
  lost_lower <- any(roles[lower] != "natural")

  class <- if (n == 4L) {
    if (!lost_upper && !lost_lower) {
      "A1"
    } else if (lost_upper && lost_lower) {
      "A3"
    } else {
      "A2"
    }
  } else if (n > 0L) {
    # B1 is three zones, B2 two, B3 one.
    paste0("B", 4L - n)
  } else if (anterior_contact) {
    # No posterior support left, and the bite rests on the front teeth alone.
    "B4"
  } else {
    any_upper <- any(occludes(roles, upper, prostheses))
    any_lower <- any(occludes(roles, lower, prostheses))
    if (any_upper && any_lower) {
      "C1"
    } else if (any_upper || any_lower) {
      "C2"
    } else {
      "C3"
    }
  }

  list(
    group = substr(class, 1L, 1L),
    class = class,
    zones = n,
    supported = supported,
    anterior_contact = anterior_contact
  )
}

#' Kayser's posterior occlusal units
#'
#' The shortened-dental-arch count (Käyser 1981): posterior occlusal support
#' weighted by what each pair is worth. **A pair of occluding premolars is one
#' unit; a pair of occluding molars is two.** A complete dentition without third
#' molars therefore has twelve.
#'
#' @section Why the weighting matters:
#' The weighting is the whole point, and dropping it is the common error -- an
#' unweighted count of occluding pairs reports eight where Kayser reports twelve,
#' and understates exactly the teeth that do the chewing. Kayser's finding was
#' that oral function is maintained with about four units left, preferably
#' symmetrically placed, and that asymmetrical loss usually needs six; those
#' numbers are not comparable with a count that weighs a molar like a premolar.
#'
#' @section Natural pairs by default, unlike Eichner:
#' The shortened dental arch is a statement about natural occluding pairs, so
#' `prostheses = FALSE` is the default here while [eichner_index()] defaults the
#' other way. The two indices measure the same mouth and answer different
#' questions, and neither default is a house style.
#'
#' Occlusal contact is not recorded in the chart; a pair is counted when both
#' positions hold a tooth. See [eichner_index()] for what that does and does not
#' license.
#'
#' @param chart An [odontogram_chart()].
#' @param prostheses Whether fixed prosthetic units may form a pair.
#' @param third_molars Whether third-molar pairs count. Usually excluded, as
#'   Kayser's arch is defined over premolars and molars one to two.
#'
#' @return A named numeric vector: `units`, the weighted total; `premolar_pairs`
#'   and `molar_pairs`, the unweighted counts behind it; and `maximum`, the
#'   units a complete dentition would have under the same arguments.
#'
#' @references
#' Käyser AF (1981). Shortened dental arches and oral function. *Journal of Oral
#' Rehabilitation* 8(5), 457-462. \doi{10.1111/j.1365-2842.1981.tb00519.x}
#'
#' @examples
#' chart <- read_odontogram(
#'   system.file("extdata", "restored-mouth.json", package = "odontogram")
#' )
#' occlusal_units(chart)
#'
#' @seealso [eichner_index()] for the support-zone classification.
#' @export
occlusal_units <- function(chart, prostheses = FALSE, third_molars = FALSE) {
  stop_if_not_chart(chart)
  stop_if_not_flag(prostheses, "prostheses")
  stop_if_not_flag(third_molars, "third_molars")

  roles <- occlusal_roles(chart)
  pairs <- .occlusal_pairs
  if (!third_molars) {
    pairs <- Filter(function(pair) !is_third_molar(pair$upper), pairs)
  }

  met <- vapply(pairs, function(pair) {
    unname(occludes(roles, pair$upper, prostheses) &&
      occludes(roles, pair$lower, prostheses))
  }, logical(1L))
  weights <- vapply(pairs, function(pair) pair$units, integer(1L))

  c(
    units = as.numeric(sum(weights[met])),
    premolar_pairs = as.numeric(sum(met & weights == 1L)),
    molar_pairs = as.numeric(sum(met & weights == 2L)),
    maximum = as.numeric(sum(weights))
  )
}

#' The number of natural teeth, and whether it is a functional dentition
#'
#' The simplest measure in oral epidemiology and one of the most used: how many
#' natural teeth are left, against the twenty-tooth criterion a WHO workshop set
#' in Oslo in 1982 on the strength of Kayser's work -- a functional, aesthetic,
#' natural dentition of at least twenty teeth, **without prosthesis**.
#'
#' @section Without prosthesis is part of the criterion:
#' An implant crown, a bridge pontic and a denture tooth are all excluded, and
#' this is not an oversight in the definition but its substance: the goal was
#' retention. A mouth with eighteen natural teeth and two implant crowns has
#' twenty functional units and is not a functional dentition in this sense.
#' [eichner_index()] takes the opposite view of the same mouth, as its own
#' definition requires.
#'
#' An unerupted tooth is not counted. It is not lost, but it is not functioning,
#' and the criterion is about function.
#'
#' @section Why a count and a flag:
#' Twenty is a threshold on a continuum, chosen for a public-health target
#' rather than found in the data, and the literature does not agree that it is
#' the right one. The count is returned beside the flag so a different threshold
#' can be applied without recomputing anything.
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars count towards the total.
#'
#' @return A named numeric vector: `teeth`, the natural teeth present;
#'   `functional`, 1 when that is at least 20 and 0 otherwise; `unerupted`, teeth
#'   under the gum, counted separately rather than silently either way; and
#'   `prosthetic`, fixed replacements, which the criterion excludes.
#'
#' @references
#' World Health Organization (1992). *A review of current recommendations for
#' the organization and administration of community oral health services in
#' Northern and Western Europe*. WHO Technical Report Series 826. Geneva: WHO.
#'
#' Käyser AF (1981). Shortened dental arches and oral function. *Journal of Oral
#' Rehabilitation* 8(5), 457-462. \doi{10.1111/j.1365-2842.1981.tb00519.x}
#'
#' @examples
#' chart <- read_odontogram(
#'   system.file("extdata", "restored-mouth.json", package = "odontogram")
#' )
#' functional_dentition(chart)
#'
#' @seealso [occlusal_units()] and [eichner_index()], which ask where the teeth
#'   are rather than how many.
#' @export
functional_dentition <- function(chart, third_molars = TRUE) {
  stop_if_not_chart(chart)
  stop_if_not_flag(third_molars, "third_molars")

  roles <- occlusal_roles(chart)
  if (!third_molars) {
    roles <- roles[!is_third_molar(names(roles))]
  }
  natural <- sum(roles == "natural")

  c(
    teeth = as.numeric(natural),
    functional = as.numeric(natural >= 20L),
    unerupted = as.numeric(sum(roles == "unerupted")),
    prosthetic = as.numeric(sum(roles == "prosthetic"))
  )
}

#' The Kennedy classification of a partially edentulous arch
#'
#' Where the gaps are, in the classification removable prosthodontics plans
#' from (Kennedy 1925), with Applegate's rules applied as far as a chart can
#' apply them.
#'
#' * **Class I** -- edentulous areas behind the remaining teeth on BOTH sides.
#' * **Class II** -- one such area, on one side.
#' * **Class III** -- an area with teeth both in front of it and behind it.
#' * **Class IV** -- a single area crossing the midline, in front of every
#'   remaining tooth.
#'
#' Each arch is classified separately, because each is restored separately.
#'
#' @section Which of Applegate's rules a chart can apply:
#' Rules 5 to 8 are geometry and are applied here: the most posterior area
#' determines the class, every other area is a modification, only their number
#' counts and not their size, and a Class IV arch has no modifications.
#'
#' Rules 1 to 4 are not geometry. They turn on decisions the chart does not
#' record -- which teeth are still to be extracted, whether a missing third or
#' second molar will be replaced, whether a standing third molar will carry the
#' denture. A chart is a record of a mouth, not of a treatment plan, so this
#' function cannot apply them and does not pretend to:
#'
#' * Rule 1 (classify after the extractions) is the caller's: classify the chart
#'   that reflects the intended end state. The engine's own plan chart is
#'   exactly that document.
#' * Rules 2 and 4 are approximated by `third_molars`, which is why it defaults
#'   to `FALSE` -- the usual case is a missing third molar nobody will replace.
#'   A second molar in the same position cannot be excluded this way, and the
#'   result will differ from a prosthodontist's for that arch.
#'
#' @section What counts as edentulous:
#' Anything that is not an erupted natural tooth: an absent position, a position
#' now carrying an implant crown or bridge pontic, and an unerupted tooth. The
#' first follows from the definition, and the other two are choices worth
#' stating. Kennedy classifies the EDENTULOUS ARCH, so what currently stands in
#' a space does not change where the space is -- which is also why Applegate's
#' first rule is about extractions and not about prostheses. An unerupted tooth
#' is counted as edentulous because the ridge over it is edentulous, and a
#' saddle would sit on it.
#'
#' This is the reverse of [eichner_index()], where a fixed prosthesis supports a
#' zone. The two indices answer different questions about the same arch.
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars are in scope. See Applegate's rules
#'   above.
#'
#' @return A list with one entry per arch, `upper` and `lower`, each itself a
#'   list: `class` (`"I"`, `"II"`, `"III"`, `"IV"`, or `NA`), `modifications`,
#'   `areas`, the edentulous spans as character vectors of FDI positions, and
#'   `note`, present only when the arch cannot be classified -- a complete arch
#'   has no edentulous area and an edentulous arch is not partially edentulous.
#'
#' @references
#' Kennedy E (1925). Partial denture construction. *Dental Items of Interest*
#' 1, 3-8.
#'
#' Applegate OC (1960). Essentials of removable partial denture prosthesis.
#' 2nd edition. Philadelphia: WB Saunders.
#'
#' @examples
#' # A bilateral free-end arch: molars gone on both sides, one gap in front.
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"toothSelection":"none"},"17":{"toothSelection":"none"},
#'      "26":{"toothSelection":"none"},"27":{"toothSelection":"none"},
#'      "22":{"toothSelection":"none"}}}'
#' )
#' kennedy_classification(chart)$upper
#'
#' @seealso [eichner_index()] for occlusal support, [functional_dentition()]
#'   for the tooth count.
#' @export
kennedy_classification <- function(chart, third_molars = FALSE) {
  stop_if_not_chart(chart)
  stop_if_not_flag(third_molars, "third_molars")

  roles <- occlusal_roles(chart)
  arches <- list(upper = .upper_arch, lower = .lower_arch)

  lapply(arches, function(arch) {
    scope <- if (third_molars) arch else arch[!is_third_molar(arch)]
    edentulous <- roles[scope] != "natural"

    if (!any(edentulous)) {
      return(list(
        class = NA_character_, modifications = NA_integer_, areas = list(),
        note = "complete arch: no edentulous area to classify"
      ))
    }
    if (all(edentulous)) {
      return(list(
        class = NA_character_, modifications = NA_integer_, areas = list(scope),
        note = "edentulous arch: the Kennedy classes describe a partially edentulous one"
      ))
    }

    # Maximal runs of consecutive edentulous positions, in anatomical order.
    runs <- split(scope[edentulous], cumsum(c(1L, diff(which(edentulous)) != 1L)))
    names(runs) <- NULL

    # A run reaching either end of the arch has no tooth behind it: Kennedy's
    # distal extension, and the only kind of area a denture cannot be tooth-borne
    # at both ends of.
    distal <- vapply(runs, function(run) {
      scope[[1L]] %in% run || scope[[length(scope)]] %in% run
    }, logical(1L))
    # Both ends inside one run would mean an edentulous arch, excluded above.
    extensions <- sum(vapply(runs, function(run) {
      (scope[[1L]] %in% run) + (scope[[length(scope)]] %in% run)
    }, integer(1L)))

    quadrant <- function(run) unique(substr(run, 1L, 1L))
    crosses_midline <- vapply(runs, function(run) length(quadrant(run)) > 1L, logical(1L))

    if (extensions >= 2L) {
      class <- "I"
      modifications <- length(runs) - sum(distal)
    } else if (extensions == 1L) {
      class <- "II"
      modifications <- length(runs) - 1L
    } else if (length(runs) == 1L && crosses_midline[[1L]]) {
      # Rule 8: a Class IV arch has no modification spaces, so a midline-crossing
      # area is only Class IV when it is the arch's only area. Otherwise rule 5
      # hands the class to the more posterior one.
      class <- "IV"
      modifications <- 0L
    } else {
      class <- "III"
      modifications <- length(runs) - 1L
    }

    list(
      class = class,
      modifications = as.integer(modifications),
      areas = runs
    )
  })
}
