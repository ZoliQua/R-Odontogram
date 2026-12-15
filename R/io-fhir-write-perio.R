# The periodontal half of a FHIR bundle.
#
# One panel Observation per tooth with periodontal data, and -- when the 2017
# classification says the patient has gingivitis or periodontitis -- one
# Condition carrying the stage, grade and extent, with the risk factors it cites
# as evidence Observations beside it.
#
# LOINC is the one external vocabulary here. Its six codes are the only ones in
# this package that are neither read from the specification nor read from the
# engine's CodeSystem: they are an external standard, and their displays come
# from LOINC itself. Everything engine-local -- every site label, every surface
# label, every index name, the smoking and diabetes concepts, the stage/grade/
# extent summaries -- is read from the vendored CodeSystem, which carries all of
# them, so they cannot drift from the codes they describe.

# Verified LOINC codes, used exactly as LOINC specifies them.
.loinc_system <- "http://loinc.org"
.loinc <- list(
  panel = c(code = "74029-0", display = "Periodontal panel"),
  pd = c(code = "32910-2", display = "Probing depth"),
  recession = c(code = "32911-0", display = "Gingival recession"),
  cal = c(code = "32912-8", display = "Clinical attachment level (calculated)"),
  furcation = c(code = "34015-8", display = "Furcation involvement"),
  smoking_status = c(code = "72166-2", display = "Tobacco smoking status"),
  hba1c = c(code = "4548-4", display = "Hemoglobin A1c/Hemoglobin.total in Blood")
)

# HL7's own R4 backport of `Observation.component.bodySite`, which is an R5-only
# field. R4 backbone elements admit no unknown properties, so a bare
# `component.bodySite` would be refused by a schema-strict R4 validator, while
# `component.extension` is legal on any backbone element -- and this URL is the
# official backport of exactly that field. It is what carries the per-component
# tooth and site qualifier: without it a panel of 24 numbers says nothing about
# which site each number belongs to.
.component_bodysite_extension <- paste0(
  "http://hl7.org/fhir/5.0/StructureDefinition/",
  "extension-Observation.component.bodySite"
)

# The four graded per-surface indices, in the order the engine emits them, each
# with the record field it reads and the local code it writes. Grades run 1-3;
# a 0 is not a grade but the absence of one, which is why it is not charted.
.perio_graded_indices <- list(
  c(field = "pi", code = "plaque-index-silness-loe"),
  c(field = "gi", code = "gingival-index-loe-silness"),
  c(field = "mpi", code = "mod-plaque-index-mombelli"),
  c(field = "mbi", code = "mod-bleeding-index-mombelli")
)

# The four O'Leary surfaces, shared by the plaque record and the graded indices.
.plaque_surfaces <- c("mesial", "distal", "buccal", "lingual")

# The furcation entrances, the union over every tooth position that has any.
.furcation_entrances <- c("mesial", "distal", "buccal", "lingual")

#' A LOINC CodeableConcept
#'
#' @param entry One entry of `.loinc`.
#' @return A CodeableConcept.
#' @noRd
fhir_loinc_concept <- function(entry) {
  fhir_concept(.loinc_system, unname(entry[["code"]]), unname(entry[["display"]]))
}

#' The tooth-and-qualifier body site of one component
#'
#' Two codings: the tooth in ISO 3950 and the qualifier -- a probing site, a
#' furcation entrance, a plaque surface -- under the engine's own system, since
#' no standard code exists for any of those qualifiers.
#'
#' @param tooth An ISO 3950 tooth code.
#' @param local_code The qualifier's engine-local code.
#' @return The extension list to attach to a component.
#' @noRd
fhir_component_body_site <- function(tooth, local_code) {
  display <- fhir_local_display(local_code)
  list(list(
    url = .component_bodysite_extension,
    valueCodeableConcept = list(
      coding = list(
        list(system = .fdi_system, code = tooth),
        list(system = spec_json("axes.json")[["localSystem"]], code = local_code, display = display)
      ),
      text = paste0("Tooth ", tooth, " \u2013 ", display)
    )
  ))
}

#' Read a per-surface or per-site integer grade map
#'
#' @param values The record's map.
#' @param keys The keys to look for, in the order they are emitted.
#' @param low,high The inclusive grade bounds.
#' @return A named numeric vector of the charted grades.
#' @noRd
fhir_graded_map <- function(values, keys, low, high) {
  if (!is.list(values)) {
    return(stats::setNames(numeric(0L), character(0L)))
  }
  grades <- vapply(keys, function(key) json_scalar_num(values[[key]]), numeric(1L))
  keep <- is.finite(grades) & grades == trunc(grades) & grades >= low & grades <= high
  grades[keep]
}

#' The periodontal panel Observation for one tooth
#'
#' @section What is and is not emitted:
#' Recession is emitted only where there IS recession: a margin at or coronal to
#' the CEJ has nothing to report under that LOINC code. Bleeding is emitted for
#' every charted site as an explicit true or false, so "charted, did not bleed"
#' stays distinguishable from "nobody probed here" -- the distinction %BOP turns
#' on. Plaque is presence-only, mirroring how the chart stores it. Suppuration
#' is never emitted at all, which is why it cannot survive a round trip.
#'
#' @param subject_ref The bundle's subject reference.
#' @param tooth An ISO 3950 tooth code.
#' @param record The tooth record.
#' @return An Observation, or `NULL` when the tooth has no periodontal data.
#' @noRd
fhir_perio_observation <- function(subject_ref, tooth, record) {
  sites <- unlist(perio_spec()[["reduction"]][["sites"]], use.names = FALSE)
  perio <- record[["perio"]]
  pd <- if (is.list(perio)) perio[["pd"]] else NULL
  gm <- if (is.list(perio)) perio[["gm"]] else NULL
  bop <- unlist(if (is.list(perio)) perio[["bop"]] else NULL, use.names = FALSE)
  bop <- bop[is.character(bop)]

  components <- list()
  push <- function(code, value_name, value, local_code) {
    component <- list(code = code)
    component[[value_name]] <- value
    component$extension <- fhir_component_body_site(tooth, local_code)
    components[[length(components) + 1L]] <<- component
  }

  for (site in sites) {
    depth <- json_scalar_num(if (is.list(pd)) pd[[site]] else NULL)
    if (!is.finite(depth)) next
    margin <- json_scalar_num(if (is.list(gm)) gm[[site]] else NULL)
    if (!is.finite(margin)) margin <- 0
    local_code <- paste0("perio-site:", site)

    push(fhir_loinc_concept(.loinc$pd), "valueQuantity", list(value = depth, unit = "mm"), local_code)
    if (margin > 0) {
      push(fhir_loinc_concept(.loinc$recession), "valueQuantity", list(value = margin, unit = "mm"), local_code)
    }
    push(
      fhir_loinc_concept(.loinc$cal), "valueQuantity",
      list(value = depth + margin, unit = "mm"), local_code
    )
    push(fhir_local_concept("perio-bop"), "valueBoolean", site %in% bop, local_code)
  }

  furcation <- fhir_graded_map(record[["furcation"]], .furcation_entrances, 1, 4)
  for (entrance in names(furcation)) {
    push(
      fhir_loinc_concept(.loinc$furcation), "valueInteger", unname(furcation[[entrance]]),
      paste0("furcation-entrance:", entrance)
    )
  }

  plaque <- unlist(record[["plaque"]], use.names = FALSE)
  plaque <- plaque[is.character(plaque)]
  for (surface in .plaque_surfaces[.plaque_surfaces %in% plaque]) {
    push(
      fhir_local_concept("plaque-surface"), "valueBoolean", TRUE,
      paste0("plaque-surface:", surface)
    )
  }

  for (index in .perio_graded_indices) {
    grades <- fhir_graded_map(record[[index[["field"]]]], .plaque_surfaces, 1, 3)
    for (surface in names(grades)) {
      push(
        fhir_local_concept(index[["code"]]), "valueInteger", unname(grades[[surface]]),
        paste0("plaque-surface:", surface)
      )
    }
  }

  # Keratinized gingiva is a single per-tooth buccal measurement, not a per-site
  # one, so there is nothing to loop over and the body site is fixed. A 0 is a
  # real measurement here -- a tooth with no keratinized gingiva at all -- and
  # not the absence of one, unlike the graded indices above.
  kg <- json_scalar_num(record[["kg"]])
  if (is.finite(kg) && kg == trunc(kg) && kg >= 0 && kg <= 15) {
    push(
      fhir_local_concept("keratinized-gingiva-width"), "valueQuantity",
      list(value = kg, unit = "mm", system = .ucum_system, code = "mm"), "site:buccal"
    )
  }

  if (length(components) == 0L) {
    return(NULL)
  }
  observation <- fhir_base_observation(subject_ref, tooth, fhir_loinc_concept(.loinc$panel))
  observation$component <- components
  observation
}

#' The panel Observations of every tooth that has periodontal data
#'
#' @param chart An [odontogram_chart()].
#' @param subject_ref The bundle's subject reference.
#' @return A list of bundle entries.
#' @noRd
fhir_perio_entries <- function(chart, subject_ref) {
  entries <- list()
  for (tooth in names(chart$teeth)) {
    record <- chart$teeth[[tooth]]
    observation <- fhir_perio_observation(subject_ref, iso3950_from_fdi(tooth, record), record)
    if (!is.null(observation)) {
      entries[[length(entries) + 1L]] <- list(resource = observation)
    }
  }
  entries
}

#' A whole-case evidence Observation
#'
#' Case-level, so it carries no body site: the per-tooth `bodySite` every other
#' Observation has does not apply to a fact about the patient.
#'
#' @param subject_ref The bundle's subject reference.
#' @param id The fixed resource id.
#' @param code The finding CodeableConcept.
#' @return An Observation.
#' @noRd
fhir_case_observation <- function(subject_ref, id, code) {
  list(
    resourceType = "Observation",
    status = "final",
    category = fhir_exam_category(),
    code = code,
    subject = list(reference = subject_ref),
    id = id
  )
}

#' The risk-factor Observations the Condition cites
#'
#' Built BEFORE the diagnosis is known and emitted whatever it is: smoking,
#' diabetes and HbA1c are charted facts about the patient in their own right,
#' not an artefact of having a diagnosis. Gated behind the Condition they would
#' be dropped for every periodontally healthy patient, and the case block would
#' come back from a round trip empty.
#'
#' @param subject_ref The bundle's subject reference.
#' @param case_block The chart's case block.
#' @return A named list of entries, in the order they are emitted.
#' @noRd
fhir_perio_evidence <- function(subject_ref, case_block) {
  if (!is.list(case_block)) {
    case_block <- list()
  }
  entries <- list()

  smoking <- json_scalar_chr(case_block[["smokingStatus"]])
  if (!is.na(smoking) && smoking %in% c("never", "former", "current")) {
    observation <- fhir_case_observation(
      subject_ref, "odontogram-perio-smoking-observation",
      fhir_loinc_concept(.loinc$smoking_status)
    )
    observation$valueCodeableConcept <- fhir_local_concept(paste0("smoking-", smoking))
    # The daily count rides as a component ON the status it qualifies, so the
    # two can never be separated. It feeds the 2017 grade, and losing it on a
    # round trip silently downgraded the classification.
    cigarettes <- json_scalar_num(case_block[["cigarettesPerDay"]])
    if (is.finite(cigarettes)) {
      observation$component <- list(list(
        code = fhir_local_concept("cigarettes-per-day"),
        valueInteger = cigarettes
      ))
    }
    entries$smoking <- observation
  }

  hba1c <- json_scalar_num(case_block[["hba1c"]])
  if (is.finite(hba1c)) {
    observation <- fhir_case_observation(
      subject_ref, "odontogram-perio-hba1c-observation", fhir_loinc_concept(.loinc$hba1c)
    )
    observation$valueQuantity <- list(value = hba1c, unit = "%", system = .ucum_system, code = "%")
    entries$hba1c <- observation
  }

  diabetes <- json_scalar_chr(case_block[["diabetesStatus"]])
  if (!is.na(diabetes) && diabetes %in% c("none", "present")) {
    observation <- fhir_case_observation(
      subject_ref, "odontogram-perio-diabetes-observation",
      fhir_local_concept("diabetes-status")
    )
    observation$valueCodeableConcept <- fhir_local_concept(paste0("diabetes-", diabetes))
    entries$diabetes <- observation
  }

  entries
}

#' The periodontal Condition and the evidence beside it
#'
#' @section Why the extent is a stage entry and not a code:
#' All periodontitis is K05.3. The molar-incisor pattern is NOT a distinct WHO
#' ICD-10 code -- K05.2 is acute periodontitis, an unrelated diagnosis, and the
#' ICD-10-CM reading of K05.2 as aggressive periodontitis does not belong on a
#' WHO-coded bundle. The pattern is carried by the extent entry instead.
#'
#' @param chart An [odontogram_chart()].
#' @param subject_ref The bundle's subject reference.
#' @return A list of bundle entries: the Condition, then its evidence. Only the
#'   evidence when the classification reports health.
#' @noRd
fhir_perio_condition_entries <- function(chart, subject_ref) {
  evidence <- fhir_perio_evidence(subject_ref, chart$case)
  evidence_entries <- lapply(names(evidence), function(name) {
    list(
      fullUrl = fhir_full_url("Observation", evidence[[name]]$id),
      resource = evidence[[name]]
    )
  })

  final <- perio_classification(chart)
  if (identical(final$diagnosis, "health")) {
    return(evidence_entries)
  }

  key <- if (identical(final$diagnosis, "gingivitis")) "gingivitis" else "periodontitis"
  who <- dx_who_coding(key)
  if (is.null(who)) {
    return(evidence_entries)
  }

  local_system <- spec_json("axes.json")[["localSystem"]]
  condition <- list(
    resourceType = "Condition",
    id = "odontogram-perio-condition",
    code = list(
      coding = list(
        list(system = .icd10_system, code = who$code, display = who$display),
        list(
          system = local_system,
          code = paste0("periodontal-diagnosis:", final$diagnosis),
          display = final$diagnosis
        )
      ),
      text = who$display
    ),
    subject = list(reference = subject_ref)
  )

  # One entry per APPLICABLE axis. The stage applies only to a periodontitis
  # case that has one; the grade applies whatever the diagnosis, because it
  # describes the patient rather than the case; the extent applies whenever
  # there is one.
  stage <- list()
  stage_entry <- function(type_code, summary_code) {
    list(type = fhir_local_concept(type_code), summary = fhir_local_concept(summary_code))
  }
  if (identical(final$diagnosis, "periodontitis") &&
    !(final$stage %in% c("na", "indeterminate"))) {
    stage[[length(stage) + 1L]] <- stage_entry("periodontal-stage", paste0("stage-", final$stage))
  }
  if (!identical(final$grade, "indeterminate")) {
    stage[[length(stage) + 1L]] <- stage_entry("periodontal-grade", paste0("grade-", final$grade))
  }
  if (!identical(final$extent, "na")) {
    stage[[length(stage) + 1L]] <- stage_entry("periodontal-extent", paste0("extent-", final$extent))
  }
  if (length(stage) > 0L) {
    condition$stage <- stage
  }

  if (length(evidence) > 0L) {
    condition$evidence <- list(list(detail = lapply(names(evidence), function(name) {
      list(reference = fhir_full_url("Observation", evidence[[name]]$id))
    })))
  }

  c(
    list(list(fullUrl = fhir_full_url("Condition", "odontogram-perio-condition"), resource = condition)),
    evidence_entries
  )
}
