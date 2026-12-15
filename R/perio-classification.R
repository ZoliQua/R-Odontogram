# The 2017 World Workshop periodontal classification.
#
# Two steps, published and tested as two steps because they fail differently.
# The REDUCTION turns a whole chart into the handful of numbers the staging
# rules look at -- per tooth the worst interdental CAL, the worst buccal/oral
# CAL and the worst probing depth, plus whether the tooth is there at all; and
# whole-mouth, one %BOP and one furcation grade. The DERIVATION turns those
# numbers into a diagnosis, a stage, a grade and an extent.
#
# An implementation can be exactly right about every threshold and still stage
# the wrong mouth, which is why the specification publishes 15 reduction vectors
# beside its 45 derivation vectors and this file is held to both.
#
# Every vocabulary, site grouping and tooth order here is READ from the vendored
# specification. The thresholds are not: they are the twenty-odd numbers of the
# 2017 case definitions, and they are implemented here and pinned by the
# vectors. See `test-perio-classification.R`.

#' The published classification vectors
#'
#' @return The parsed `perio-classification-vectors.json`.
#' @noRd
perio_spec <- function() {
  spec_json("perio-classification-vectors.json")
}

#' The 32 FDI positions the reduction visits, in the engine's order
#'
#' Read from the specification rather than restated: a consumer reducing a chart
#' has to visit the same positions in the same sequence, and the sequence is the
#' one the engine's own reduction walks.
#'
#' @return A numeric vector of 32 FDI tooth numbers.
#' @noRd
perio_teeth_in_order <- function() {
  as.numeric(unlist(perio_spec()[["reduction"]][["teethInOrder"]], use.names = FALSE))
}

#' The two arch sequences adjacency is measured along
#'
#' Derived from the published tooth order by quadrant, not restated: the upper
#' arch is quadrants 1 and 2 in that order, the lower arch quadrants 4 and 3.
#' Two teeth are adjacent when they are consecutive within ONE sequence, which
#' is what makes 11/21 and 41/31 adjacent across the midline and 28/48 not
#' adjacent at all -- they are in different arches.
#'
#' @return A list of two numeric vectors.
#' @noRd
perio_arch_sequences <- function() {
  teeth <- perio_teeth_in_order()
  quadrant <- teeth %/% 10
  list(upper = teeth[quadrant %in% c(1, 2)], lower = teeth[quadrant %in% c(3, 4)])
}

#' Whether two teeth are arch-adjacent
#'
#' @param a,b FDI tooth numbers.
#' @return `TRUE` when the two are consecutive positions in the same arch.
#' @noRd
perio_adjacent <- function(a, b) {
  for (sequence in perio_arch_sequences()) {
    ia <- match(a, sequence)
    ib <- match(b, sequence)
    if (!is.na(ia) && !is.na(ib) && abs(ia - ib) == 1L) {
      return(TRUE)
    }
  }
  FALSE
}

#' JavaScript's rounding, for one published number
#'
#' `%BOP` is published as a percentage rounded to one decimal, produced by the
#' engine's `Math.round(x * 1000) / 10`. R's [round()] rounds a half to even
#' and JavaScript rounds it up, so 12.35 would come back as 12.3 here and 12.4
#' there -- a difference of one tenth in a number a conformance test compares
#' exactly. Only non-negative values reach this.
#'
#' @param x A non-negative number.
#' @return The value rounded half-up.
#' @noRd
round_half_up <- function(x) {
  floor(x + 0.5)
}

#' Reduce a chart to the numbers the staging rules read
#'
#' @param chart An [odontogram_chart()], or a payload list.
#' @return The derivation input, in the shape the specification publishes.
#' @noRd
perio_reduce <- function(teeth_payload, case_block) {
  reduction <- perio_spec()[["reduction"]]
  sites <- unlist(reduction[["sites"]], use.names = FALSE)
  interdental <- unlist(reduction[["interdentalSites"]], use.names = FALSE)
  buccal_oral <- unlist(reduction[["buccalOralSites"]], use.names = FALSE)
  absent <- unlist(reduction[["presentSelections"]][["absent"]], use.names = FALSE)

  charted_sites <- 0L
  bleeding_sites <- 0L
  max_furcation <- NULL

  teeth <- lapply(perio_teeth_in_order(), function(tooth_no) {
    record <- teeth_payload[[as.character(tooth_no)]]
    if (!is.list(record)) {
      record <- list()
    }

    # An absent or malformed selection reads as present: the field's own default
    # is `tooth-base`, and a tooth never touched at all is a present tooth. Only
    # a gap and an implant are absent -- an extraction socket and an under-gum
    # tooth COUNT, and they are part of the extent denominator.
    selection <- json_scalar_chr(record[["toothSelection"]])
    present <- is.na(selection) || !(selection %in% absent)

    perio <- record[["perio"]]
    pd <- if (is.list(perio)) perio[["pd"]] else NULL
    gm <- if (is.list(perio)) perio[["gm"]] else NULL
    bop <- unlist(if (is.list(perio)) perio[["bop"]] else NULL, use.names = FALSE)
    bop <- bop[is.character(bop)]

    interdental_cal <- 0
    buccal_oral_cal <- 0
    max_pd <- 0
    if (is.list(pd)) {
      for (site in sites) {
        depth <- json_scalar_num(pd[[site]])
        # A site is charted once its depth is set. BOP on a site with no depth
        # counts in NEITHER the numerator nor the denominator -- it is a mark on
        # a site nobody probed.
        if (!is.finite(depth)) next
        charted_sites <<- charted_sites + 1L
        if (site %in% bop) bleeding_sites <<- bleeding_sites + 1L
        if (depth > max_pd) max_pd <- depth

        # The gingival margin is signed: recession positive, a coronal margin
        # negative, and absent means a margin at the CEJ rather than unknown.
        margin <- json_scalar_num(if (is.list(gm)) gm[[site]] else NULL)
        cal <- depth + if (is.finite(margin)) margin else 0
        # TWO independent maxima, not one over all six sites: a single maximum
        # reports a buccal pocket as interdental attachment loss, and
        # interdental loss is what the primary case definition turns on.
        if (site %in% interdental && cal > interdental_cal) interdental_cal <- cal
        if (site %in% buccal_oral && cal > buccal_oral_cal) buccal_oral_cal <- cal
      }
    }

    furcation <- record[["furcation"]]
    if (is.list(furcation)) {
      for (entrance in names(furcation)) {
        grade <- json_scalar_num(furcation[[entrance]])
        if (is.finite(grade) && (is.null(max_furcation) || grade > max_furcation)) {
          max_furcation <<- grade
        }
      }
    }

    list(
      toothNo = tooth_no,
      interdentalCal = interdental_cal,
      buccalOralCal = buccal_oral_cal,
      maxPd = max_pd,
      present = present
    )
  })

  bop_percent <- if (charted_sites > 0L) {
    round_half_up(bleeding_sites / charted_sites * 1000) / 10
  } else {
    0
  }

  list(
    teeth = teeth,
    bopPercent = bop_percent,
    maxFurcation = max_furcation,
    meta = perio_meta(case_block)
  )
}

#' The case-level metadata the derivation reads
#'
#' Defaults exactly as the engine's own does: a missing or non-numeric number is
#' not charted, and a status outside its published value set reads as unknown
#' rather than being passed through -- a chart from a newer engine must stay
#' readable, and an unrecognized status is not evidence of anything.
#'
#' @param case_block The payload's `case` object, or `NULL`.
#' @return The `meta` struct.
#' @noRd
perio_meta <- function(case_block) {
  if (!is.list(case_block)) {
    case_block <- list()
  }
  number <- function(field) {
    value <- json_scalar_num(case_block[[field]])
    if (is.finite(value)) value else NULL
  }
  enum <- function(field, allowed) {
    value <- json_scalar_chr(case_block[[field]])
    if (!is.na(value) && value %in% allowed) value else allowed[[1L]]
  }
  list(
    age = number("age"),
    maxRblPercent = number("maxRblPercent"),
    toothLossPerio = number("toothLossPerio"),
    smokingStatus = enum("smokingStatus", c("unknown", "never", "former", "current")),
    cigarettesPerDay = number("cigarettesPerDay"),
    diabetesStatus = enum("diabetesStatus", c("unknown", "none", "present")),
    hba1c = number("hba1c")
  )
}

#' The 2017 primary case definition
#'
#' Periodontitis needs interdental attachment loss at two NON-adjacent teeth. A
#' single site, or loss confined to neighbours, is more consistent with a local
#' defect than with a periodontitis case. A buccal/oral fallback additionally
#' qualifies a case through two teeth with buccal/oral CAL of 3 mm or more AND a
#' true pocket deeper than 3 mm -- the case where the papilla is intact but
#' there is frank attachment loss on the free surfaces.
#'
#' Both criteria look at PRESENT teeth only: a missing tooth has no attachment
#' left to lose.
#'
#' @param teeth The reduced per-tooth inputs.
#' @param bop_percent Whole-mouth %BOP.
#' @return One of `"health"`, `"gingivitis"`, `"periodontitis"`.
#' @noRd
perio_derive_diagnosis <- function(teeth, bop_percent) {
  present <- Filter(function(t) isTRUE(t$present), teeth)

  affected <- Filter(function(t) t$interdentalCal >= 1, present)
  if (length(affected) >= 2L) {
    for (i in seq_len(length(affected) - 1L)) {
      for (j in seq(i + 1L, length(affected))) {
        if (!perio_adjacent(affected[[i]]$toothNo, affected[[j]]$toothNo)) {
          return("periodontitis")
        }
      }
    }
  }

  qualifying <- Filter(function(t) t$buccalOralCal >= 3 && t$maxPd > 3, present)
  if (length(qualifying) >= 2L) {
    return("periodontitis")
  }
  if (bop_percent >= 10) {
    return("gingivitis")
  }
  "health"
}

#' The stage
#'
#' Severity from the worst interdental CAL or the worst radiographic bone loss,
#' whichever is higher, then raised -- never lowered -- by complexity (a pocket
#' of 6 mm or more, or a furcation of Glickman grade II or more) and by tooth
#' loss attributable to periodontitis, which is a severity criterion in its own
#' right: stages I and II have none, stage III has one to four teeth, and five
#' or more is stage IV.
#'
#' @param teeth The reduced per-tooth inputs.
#' @param meta The case metadata.
#' @param max_furcation The whole-mouth maximum furcation grade, or `NULL`.
#' @return A stage, or `"indeterminate"` when neither CAL nor bone loss is known.
#' @noRd
perio_derive_stage <- function(teeth, meta, max_furcation) {
  present <- Filter(function(t) isTRUE(t$present), teeth)
  max_cal <- max(c(0, vapply(present, function(t) t$interdentalCal, numeric(1L))))

  cal_band <- if (max_cal >= 5) 3L else if (max_cal >= 3) 2L else if (max_cal >= 1) 1L else NULL
  rbl_band <- if (is.null(meta$maxRblPercent)) {
    NULL
  } else if (meta$maxRblPercent > 33) {
    3L
  } else if (meta$maxRblPercent >= 15) {
    2L
  } else {
    1L
  }

  if (is.null(cal_band) && is.null(rbl_band)) {
    return("indeterminate")
  }

  band <- max(c(0L, cal_band, rbl_band))

  max_pd <- max(c(0, vapply(present, function(t) t$maxPd, numeric(1L))))
  if (max_pd >= 6 || (!is.null(max_furcation) && max_furcation >= 2)) {
    band <- max(band, 3L)
  }
  if (!is.null(meta$toothLossPerio) && meta$toothLossPerio >= 1) {
    band <- max(band, 3L)
  }

  stage <- c("I", "II", "III")[[band]]
  if (!is.null(meta$toothLossPerio) && meta$toothLossPerio >= 5) {
    stage <- "IV"
  }
  stage
}

#' The grade
#'
#' Rate of progression, from the ratio of bone loss to age where both are known,
#' then raised by the two risk modifiers. Smoking and diabetes can only raise it:
#' a known "never smoked" is a known fact that does not escalate, which is why
#' it reads as A rather than as missing. When no direct evidence exists and both
#' modifiers are unknown, the grade is indeterminate rather than assumed
#' moderate; when a modifier IS known, moderate is the baseline the modifier
#' escalates from.
#'
#' @param meta The case metadata.
#' @return A list of `grade` and the three provenance `buckets`.
#' @noRd
perio_derive_grade <- function(meta) {
  direct <- NULL
  if (!is.null(meta$age) && meta$age > 0 && !is.null(meta$maxRblPercent)) {
    ratio <- meta$maxRblPercent / meta$age
    direct <- if (ratio > 1) "C" else if (ratio >= 0.25) "B" else "A"
  }

  smoking <- "A"
  if (identical(meta$smokingStatus, "current")) {
    smoking <- if (!is.null(meta$cigarettesPerDay) && meta$cigarettesPerDay >= 10) "C" else "B"
  }

  diabetes <- "A"
  if (identical(meta$diabetesStatus, "present")) {
    diabetes <- if (!is.null(meta$hba1c) && meta$hba1c >= 7) "C" else "B"
  }

  buckets <- list(smoking = smoking, diabetes = diabetes, direct = direct)

  if (is.null(direct) &&
    identical(meta$smokingStatus, "unknown") &&
    identical(meta$diabetesStatus, "unknown")) {
    return(list(grade = "indeterminate", buckets = buckets))
  }

  baseline <- if (is.null(direct)) "B" else direct
  order <- c("A", "B", "C")
  grade <- order[[max(match(c(baseline, smoking, diabetes), order))]]
  list(grade = grade, buckets = buckets)
}

#' The extent
#'
#' The molar-incisor pattern is checked FIRST and is not gated by the 30%
#' threshold. A case can have every first molar and every incisor affected --
#' well over 30% of a dentition by tooth count -- and still be that distinctive
#' pattern rather than a generalized case, precisely BECAUSE the canines and
#' premolars are spared.
#'
#' @param teeth The reduced per-tooth inputs.
#' @return One of `"molar-incisor"`, `"localized"`, `"generalized"`.
#' @noRd
perio_derive_extent <- function(teeth) {
  present <- Filter(function(t) isTRUE(t$present), teeth)
  affected <- Filter(function(t) t$interdentalCal >= 1, present)

  if (length(affected) > 0L) {
    position <- vapply(affected, function(t) t$toothNo %% 10, numeric(1L))
    molar <- position %in% c(6, 7, 8)
    incisor <- position %in% c(1, 2)
    if (all(molar | incisor) && any(molar) && any(incisor)) {
      return("molar-incisor")
    }
  }

  if (length(present) == 0L) {
    return("localized")
  }
  if (length(affected) / length(present) < 0.3) "localized" else "generalized"
}

#' The derivation itself
#'
#' Stage and extent describe a periodontitis case, so they read `"na"` when the
#' diagnosis is not periodontitis. The grade does not: it describes the patient's
#' rate of progression and risk, and is reported whatever the diagnosis.
#'
#' @param input A reduced derivation input.
#' @return The derived classification.
#' @noRd
perio_derive <- function(input) {
  diagnosis <- perio_derive_diagnosis(input$teeth, input$bopPercent)
  graded <- perio_derive_grade(input$meta)

  if (!identical(diagnosis, "periodontitis")) {
    return(list(
      diagnosis = diagnosis, stage = "na", grade = graded$grade,
      extent = "na", buckets = graded$buckets
    ))
  }
  list(
    diagnosis = diagnosis,
    stage = perio_derive_stage(input$teeth, input$meta, input$maxFurcation),
    grade = graded$grade,
    extent = perio_derive_extent(input$teeth),
    buckets = graded$buckets
  )
}

#' The clinician's per-axis overrides
#'
#' An override names a concrete clinical value, so the derivation's two
#' placeholders -- `"na"` and `"indeterminate"` -- are deliberately not
#' overridable values, and an override outside its axis's set is ignored rather
#' than applied: the derived value wins.
#'
#' @param derived The derived classification.
#' @param case_block The payload's `case` object, or `NULL`.
#' @return A list of the final value and an `overridden` flag per axis.
#' @noRd
perio_apply_overrides <- function(derived, case_block) {
  if (!is.list(case_block)) {
    case_block <- list()
  }
  allowed <- list(
    diagnosis = c("health", "gingivitis", "periodontitis"),
    stage = c("I", "II", "III", "IV"),
    grade = c("A", "B", "C"),
    extent = c("localized", "generalized", "molar-incisor")
  )
  final <- list()
  overridden <- logical()
  for (axis in names(allowed)) {
    value <- json_scalar_chr(case_block[[paste0(axis, "Override")]])
    use <- !is.na(value) && value %in% allowed[[axis]]
    final[[axis]] <- if (use) value else derived[[axis]]
    overridden[[axis]] <- use
  }
  list(final = final, overridden = overridden)
}

#' The periodontal classification of a chart
#'
#' The 2017 World Workshop classification -- diagnosis, stage, grade and extent
#' -- derived from the chart's periodontal measurements and case context, with
#' any per-axis override the clinician pinned applied on top.
#'
#' @section What drives each axis:
#' The **diagnosis** turns on interdental attachment loss at two non-adjacent
#' teeth, with a buccal/oral fallback; failing that, a whole-mouth bleeding score
#' of 10% or more is gingivitis. The **stage** comes from the worst interdental
#' CAL or the worst radiographic bone loss, raised by a deep pocket, a furcation
#' of grade II or more, or tooth loss attributable to periodontitis. The
#' **grade** comes from bone loss relative to age, raised by smoking and by
#' diabetes. The **extent** is the molar-incisor pattern where the affected teeth
#' are exactly molars and incisors, otherwise a 30% split between localized and
#' generalized.
#'
#' @section Absent data:
#' `stage` and `extent` read `"na"` when the diagnosis is not periodontitis --
#' they describe a periodontitis case. `stage` reads `"indeterminate"` when
#' neither attachment loss nor bone loss is recorded, and `grade` reads
#' `"indeterminate"` when there is no bone-loss-to-age ratio and neither risk
#' modifier is known. A charted 0 and a site nobody probed are not
#' distinguishable here: both read as no attachment loss at that site.
#'
#' @section This is a derivation, not a diagnosis:
#' It reproduces the engine's derivation so the two agree on the same chart. It
#' is not a substitute for a clinician's reading of the case, and the override
#' fields exist precisely because the clinician's reading governs.
#'
#' @param chart An [odontogram_chart()].
#'
#' @return A list with the final `diagnosis`, `stage`, `grade` and `extent`; an
#'   `overridden` logical naming which of the four the chart pinned; `derived`,
#'   the four values before any override; and `buckets`, the provenance of the
#'   grade -- the bone-loss-to-age band (`NULL` when it cannot be computed) and
#'   the smoking and diabetes bands. `buckets` is provenance only: never
#'   re-derive the grade from it, because the grade can read `"indeterminate"`
#'   while every bucket reads a concrete value.
#'
#' @examples
#' # Deep interdental pockets at two non-adjacent teeth, in a heavy smoker.
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"perio":{"pd":{"MB":7},"gm":{"MB":2}}},
#'      "26":{"perio":{"pd":{"MB":7},"gm":{"MB":2}}}},
#'     "case":{"smokingStatus":"current","cigarettesPerDay":20}}'
#' )
#' classification <- perio_classification(chart)
#' classification[c("diagnosis", "stage", "grade", "extent")]
#'
#' # What drove the grade, and whether the clinician pinned any axis:
#' classification$buckets
#' classification$overridden
#'
#' @seealso [odontogram_diagnoses()] for the per-tooth diagnoses, which the 2017
#'   classification deliberately does not cover.
#' @export
perio_classification <- function(chart) {
  stop_if_not_chart(chart)
  input <- perio_reduce(chart$teeth, chart$case)
  derived <- perio_derive(input)
  applied <- perio_apply_overrides(derived, chart$case)
  c(
    applied$final,
    list(
      overridden = applied$overridden,
      derived = derived[c("diagnosis", "stage", "grade", "extent")],
      buckets = derived$buckets
    )
  )
}
