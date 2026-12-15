# Per-tooth dental diagnoses, derived from a chart.
#
# The codes and the rules both come from `inst/spec/dx-diagnoses.json`. The
# catalog is read straight out of it -- 27 ICD-10 codes and their SNOMED slots
# are data and are never retyped here. The RULES cannot be read, because they
# are not a table: they have an ordering, an override that replaces a code
# rather than adding one, a three-way OR, and a presence gate that applies to
# some findings and not others. So they are implemented here, and held to the
# 57 input/output vectors the same file publishes -- which is the whole reason
# those vectors exist. `test-conformance-spec.R` runs every one of them.
#
# The derivation is deliberately a mirror of the engine's, including its order.
# A diagnosis set is per tooth and deduplicated, and the order findings are
# added in decides the order Conditions appear in a FHIR bundle.

# Tooth selections that are not a natural present tooth. Every hard-tissue
# finding is gated on this: an implant has no enamel, dentine or pulp, and an
# unerupted or extracted tooth cannot be examined. The tooth-STATUS findings
# (tooth loss, retained root, peri-implant disease) are deliberately outside the
# gate -- they are findings *about* a tooth that is not normally present.
.dx_absent_selections <- c("implant", "none", "tooth-under-gum", "no-tooth-after-extraction")

# enum field -> value -> diagnosis key. Order matters: it is the order the
# diagnoses are added in, and therefore the order their Conditions appear.
.dx_enum_rules <- list(
  rootCaries = c(active = "cariesCementum", `active-cavitated` = "cariesCementum", arrested = "cariesArrested"),
  wearEdge = c(attrition = "attrition", erosion = "erosion"),
  wearCervical = c(abrasion = "abrasion", erosion = "erosion", abfraction = "abfraction"),
  resorptionType = c(internal = "resorption", `external-cervical` = "resorption"),
  discoloration = c(
    fluorosis = "fluorosis", tetracycline = "tetracyclineStain",
    nonvital = "postEruptiveColour", extrinsic = "postEruptiveColour", other = "postEruptiveColour"
  )
)

.dx_pulp_rules <- c(
  `reversible-pulpitis` = "pulpitis", `irreversible-pulpitis` = "pulpitis", necrosis = "pulpNecrosis"
)

.dx_apical_rules <- c(
  `symptomatic-apical-periodontitis` = "apicalPeriodontitisAcute",
  `asymptomatic-apical-periodontitis` = "apicalPeriodontitisChronic",
  `acute-apical-abscess` = "periapicalAbscess",
  `chronic-apical-abscess` = "periapicalAbscessSinus",
  `condensing-osteitis` = "condensingOsteitis"
)

# Peri-implant disease, implant teeth only. Neither key has a WHO ICD-10 code,
# so both are derived and then emit no Condition at all -- the diagnosis is
# real, the coding does not exist.
.dx_periimplant_rules <- c(
  mucositis = "periImplantMucositis",
  `peri-implantitis-mild` = "periImplantitis",
  `peri-implantitis-moderate` = "periImplantitis",
  `peri-implantitis-severe` = "periImplantitis"
)

# Radiographic depth letter -> the involvement it reports. E1/E2 are enamel,
# D1-D3 dentine; there is no third level.
.dx_radiographic_depth <- c(E1 = "enamel", E2 = "enamel", D1 = "dentine", D2 = "dentine", D3 = "dentine")

# The three surfaces a lesion can be charted on that are not a pit or fissure
# get the smooth-surface code; only an occlusal surface is pit-and-fissure.
.dx_pit_fissure_surface <- "occlusal"

#' The published diagnosis spec
#'
#' @return The parsed `dx-diagnoses.json`.
#' @noRd
dx_spec <- function() {
  spec_json("dx-diagnoses.json")
}

#' The coded dental-diagnosis catalog
#'
#' One row per diagnosis the package can derive or decode, with the WHO ICD-10
#' code and title and the SNOMED CT concept the specification publishes for it.
#' Read from the vendored specification, never retyped.
#'
#' @section Uncoded diagnoses:
#' Two keys have no WHO ICD-10 code at all -- peri-implant mucositis and
#' peri-implantitis are not in ICD-10. They are still derived, and
#' [odontogram_diagnoses()] reports them, but a FHIR export emits no `Condition`
#' for them: there is nothing to code it with. `icd10` is `NA` for those rows,
#' which is the honest reading of "the disease exists and the classification
#' does not".
#'
#' @return A data frame with one row per diagnosis and the columns `key`,
#'   `icd10`, `icd10_display`, `snomed`, and `per_tooth` -- `FALSE` for the two
#'   whole-mouth periodontal diagnoses, which come from the 2017 classification
#'   rather than from a tooth (see [perio_classification()]).
#'
#' @examples
#' head(odontogram_diagnosis_codes())
#'
#' @seealso [odontogram_diagnoses()] to derive them from a chart.
#' @export
odontogram_diagnosis_codes <- function() {
  spec <- dx_spec()
  codes <- spec[["codes"]]
  not_per_tooth <- vapply(spec[["notDerivedPerTooth"]], function(e) json_scalar_chr(e[["key"]]), character(1L))
  data.frame(
    key = names(codes),
    icd10 = vapply(codes, function(c) json_scalar_chr(c[["icd10"]]), character(1L), USE.NAMES = FALSE),
    icd10_display = vapply(codes, function(c) json_scalar_chr(c[["icd10Display"]]), character(1L), USE.NAMES = FALSE),
    snomed = vapply(codes, function(c) json_scalar_chr(c[["snomed"]]), character(1L), USE.NAMES = FALSE),
    per_tooth = !(names(codes) %in% not_per_tooth),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

#' Whether a tooth record is a natural, present tooth
#'
#' An absent or malformed `toothSelection` reads as present: the field's own
#' default is `tooth-base`, and a record that never set it is a present tooth.
#'
#' @param record A tooth record.
#' @return `TRUE` when hard-tissue findings on this tooth count.
#' @noRd
dx_is_natural_present <- function(record) {
  selection <- json_scalar_chr(record[["toothSelection"]])
  if (is.na(selection)) {
    return(TRUE)
  }
  !(selection %in% .dx_absent_selections)
}

#' The most severe caries involvement on a tooth
#'
#' One `Condition` per tooth, so one depth and one surface type per tooth: the
#' tooth takes its deepest involvement, and the surface type is read from the
#' surfaces that are at that depth.
#'
#' @section Why the severity score is not always a depth:
#' `cariesSeverity` holds an ICDAS depth on an unfilled surface and a CARS
#' activity score on a filled one. CARS grades a recurrent lesion's extent and
#' activity, not how far it reaches, so it is NOT read as a depth -- the tooth
#' comes back with an unknown depth, which is exactly what the unrefined K02
#' means. Reading it would claim "limited to enamel" from a number that never
#' said so, and a legacy payload infers the score 3 on precisely those surfaces.
#' A radiographic depth is read either way, because a radiograph measures depth
#' whether or not the surface carries a filling.
#'
#' @param record A tooth record.
#' @return A list with `depth` (`"enamel"`, `"dentine"` or `NULL`) and `surface`
#'   (`"pit-fissure"`, `"smooth"` or `NULL`).
#' @noRd
dx_caries_detail <- function(record) {
  ids <- unlist(record[["caries"]], use.names = FALSE)
  ids <- ids[is.character(ids)]
  radio <- record[["radiographicDepth"]]
  severity <- record[["cariesSeverity"]]
  filled <- names(record[["fillingSurfaceMaterials"]])

  surfaces <- character(0L)
  best <- NULL
  best_surfaces <- character(0L)
  rank <- c(enamel = 1L, dentine = 2L)

  for (id in ids) {
    surface <- sub("^caries-", "", id)
    surfaces <- c(surfaces, surface)

    depth <- unname(.dx_radiographic_depth[json_scalar_chr(radio[[surface]])])
    if (is.na(depth)) depth <- NULL
    if (is.null(depth) && !(surface %in% filled)) {
      score <- json_scalar_num(severity[[surface]])
      if (!is.na(score)) {
        depth <- if (score >= 4) "dentine" else if (score >= 1) "enamel" else NULL
      }
    }
    if (is.null(depth)) next

    if (is.null(best) || rank[[depth]] > rank[[best]]) {
      best <- depth
      best_surfaces <- surface
    } else if (identical(depth, best)) {
      best_surfaces <- c(best_surfaces, surface)
    }
  }

  pool <- if (is.null(best)) surfaces else best_surfaces
  surface_type <- if (length(pool) == 0L) {
    NULL
  } else if (.dx_pit_fissure_surface %in% pool) {
    "pit-fissure"
  } else {
    "smooth"
  }
  list(depth = best, surface = surface_type)
}

#' Apply a tooth's diagnosis overrides to its derived key set
#'
#' `suppress` always applies: un-coding a finding is never an invention. `add`
#' is refused on a tooth the presence gate already refused, so a missing tooth
#' cannot acquire caries by override. An override naming a key outside the
#' catalog is ignored rather than refused -- a chart from a newer engine has to
#' stay readable.
#'
#' @param keys The derived keys, in derivation order.
#' @param overrides The record's `dxOverrides`.
#' @param allow_add Whether `add` may inject a key.
#' @param catalog The catalog's key names.
#' @return The keys after the overrides.
#' @noRd
dx_apply_overrides <- function(keys, overrides, allow_add, catalog) {
  if (!is.list(overrides) || length(overrides) == 0L) {
    return(keys)
  }
  for (key in names(overrides)) {
    if (!(key %in% catalog)) next
    mode <- json_scalar_chr(overrides[[key]])
    if (identical(mode, "suppress")) {
      keys <- keys[keys != key]
    } else if (identical(mode, "add") && allow_add && !(key %in% keys)) {
      keys <- c(keys, key)
    }
  }
  keys
}

#' Derive the per-tooth diagnoses of a chart's teeth
#'
#' The shape mirrors the specification's vectors exactly, so the conformance
#' test can compare the two without translating either.
#'
#' @param teeth The payload's `teeth` object.
#' @return A list of lists, each with `toothNo`, `key` and -- for caries only --
#'   `detail`.
#' @noRd
dx_derive <- function(teeth) {
  catalog <- names(dx_spec()$codes)
  out <- list()
  for (tooth_no in names(teeth)) {
    record <- teeth[[tooth_no]]
    if (!is.list(record)) next
    keys <- character(0L)
    natural <- dx_is_natural_present(record)
    selection <- json_scalar_chr(record[["toothSelection"]])
    substrate <- json_scalar_chr(record[["toothSubstrate"]])

    # Tooth-status findings, outside the presence gate.
    if (identical(selection, "no-tooth-after-extraction")) keys <- c(keys, "toothLoss")
    if (identical(substrate, "radix") && !identical(selection, "no-tooth-after-extraction")) {
      keys <- c(keys, "retainedRoot")
    }
    if (identical(selection, "implant")) {
      key <- unname(.dx_periimplant_rules[json_scalar_chr(record[["periImplant"]])])
      if (!is.na(key)) keys <- c(keys, key)
    }

    if (natural) {
      caries_ids <- unlist(record[["caries"]], use.names = FALSE)
      if (length(caries_ids) > 0L) keys <- c(keys, "caries")
      for (field in names(.dx_enum_rules)) {
        key <- unname(.dx_enum_rules[[field]][json_scalar_chr(record[[field]])])
        if (!is.na(key)) keys <- c(keys, key)
      }
      if (isTRUE(json_scalar_lgl(record[["calculus"]]))) keys <- c(keys, "calculus")
      pulp <- unname(.dx_pulp_rules[json_scalar_chr(record[["pulpDx"]])])
      if (!is.na(pulp)) keys <- c(keys, pulp)
      # A cyst lesion subtype REPLACES the apical diagnosis; a granuloma does not.
      if (identical(json_scalar_chr(record[["periapicalType"]]), "cyst")) {
        keys <- c(keys, "radicularCyst")
      } else {
        apical <- unname(.dx_apical_rules[json_scalar_chr(record[["apicalDx"]])])
        if (!is.na(apical)) keys <- c(keys, apical)
      }
      broken <- vapply(
        c("brokenMesial", "brokenIncisal", "brokenDistal"),
        function(f) isTRUE(json_scalar_lgl(record[[f]])),
        logical(1L)
      )
      if (any(broken)) keys <- c(keys, "toothFracture")
    }

    keys <- unique(keys)
    keys <- dx_apply_overrides(keys, record[["dxOverrides"]], natural, catalog)

    for (key in keys) {
      entry <- list(toothNo = tooth_no, key = key)
      if (identical(key, "caries")) entry$detail <- dx_caries_detail(record)
      out[[length(out) + 1L]] <- entry
    }
  }
  out
}

#' The WHO ICD-10 coding for a derived diagnosis
#'
#' The catalog entry, refined by the detail where the specification publishes a
#' refinement. WHO refines caries by depth only; there are no WHO subcodes for
#' periodontitis severity or extent.
#'
#' @param key A diagnosis key.
#' @param detail The entry's `detail`, or `NULL`.
#' @return A list with `code` and `display`, or `NULL` when the diagnosis has no
#'   WHO code at all.
#' @noRd
dx_who_coding <- function(key, detail = NULL) {
  spec <- dx_spec()
  entry <- spec[["codes"]][[key]]
  if (is.null(entry)) {
    return(NULL)
  }
  depth <- if (is.list(detail)) json_scalar_chr(detail[["depth"]]) else NA_character_
  if (identical(key, "caries") && !is.na(depth)) {
    refined <- spec[["whoRefinement"]][["caries"]][["depth"]][[depth]]
    if (!is.null(refined)) {
      return(list(code = json_scalar_chr(refined[["code"]]), display = json_scalar_chr(refined[["display"]])))
    }
  }
  code <- json_scalar_chr(entry[["icd10"]])
  if (is.na(code)) {
    return(NULL)
  }
  list(code = code, display = json_scalar_chr(entry[["icd10Display"]]))
}

#' Dental diagnoses derived from a chart
#'
#' The coded diagnoses a chart implies, one row per tooth per diagnosis. This is
#' what the engine's FHIR export turns into `Condition` resources, and
#' [write_fhir()] uses the same derivation.
#'
#' @section What this is and is not:
#' These are *derived*, not authored: the chart records findings -- a carious
#' surface, a necrotic pulp, an extraction socket -- and the diagnosis is what
#' those findings mean in ICD-10. A clinician can override the result per tooth
#' through the chart's own `dxOverrides`, and those overrides are honoured here.
#'
#' Two of them have no ICD-10 code (see [odontogram_diagnosis_codes()]), so
#' `icd10` is `NA` on those rows and a FHIR export emits nothing for them.
#'
#' The two periodontal diagnoses are NOT here. Periodontitis and gingivitis are
#' whole-mouth findings derived by the 2017 World Workshop classification, not
#' from any one tooth -- see [perio_classification()].
#'
#' @section The caries depth:
#' A caries row carries the depth and surface type its ICD-10 code is refined
#' by. `depth` is `NA` when the chart holds no depth evidence for the tooth,
#' which includes the case where the only severity score sits on a filled
#' surface: there the score is a recurrent-lesion activity grade, not a depth,
#' and is deliberately not read as one.
#'
#' @param chart An [odontogram_chart()].
#'
#' @return A data frame with one row per derived diagnosis and the columns
#'   `tooth`, `key`, `icd10`, `display`, `depth` and `surface`. `icd10` and
#'   `display` are the WHO coding after refinement. Zero rows when the chart
#'   implies no diagnosis.
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{"26":{"caries":["caries-occlusal"],
#'      "cariesSeverity":{"occlusal":5}},"17":{"toothSelection":"no-tooth-after-extraction"}}}'
#' )
#' odontogram_diagnoses(chart)
#'
#' @seealso [odontogram_diagnosis_codes()] for the catalog,
#'   [perio_classification()] for the whole-mouth periodontal diagnosis.
#' @export
odontogram_diagnoses <- function(chart) {
  stop_if_not_chart(chart)
  derived <- dx_derive(chart$teeth)
  if (length(derived) == 0L) {
    return(data.frame(
      tooth = character(0L), key = character(0L), icd10 = character(0L),
      display = character(0L), depth = character(0L), surface = character(0L),
      row.names = NULL, stringsAsFactors = FALSE
    ))
  }
  codes <- lapply(derived, function(d) dx_who_coding(d$key, d$detail))
  data.frame(
    tooth = vapply(derived, function(d) d$toothNo, character(1L)),
    key = vapply(derived, function(d) d$key, character(1L)),
    icd10 = vapply(codes, function(c) if (is.null(c)) NA_character_ else c$code, character(1L)),
    display = vapply(codes, function(c) if (is.null(c)) NA_character_ else c$display, character(1L)),
    depth = vapply(derived, function(d) {
      if (is.null(d$detail) || is.null(d$detail[["depth"]])) NA_character_ else d$detail[["depth"]]
    }, character(1L)),
    surface = vapply(derived, function(d) {
      if (is.null(d$detail) || is.null(d$detail[["surface"]])) NA_character_ else d$detail[["surface"]]
    }, character(1L)),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}
