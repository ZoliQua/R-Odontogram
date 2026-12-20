# Writing a chart out as a FHIR R4 bundle.
#
# The inverse of `io-fhir.R`, and the half that makes this package usable
# against a FHIR server in both directions. Everything coded here is read from
# the vendored specification: the axis order and every finding code come from
# `axes.json`, every value's coding from its `valueGroups` entry, the engine's
# own CodeSystem resource is emitted verbatim out of `terminology/`, and the
# diagnosis catalog and Condition shape out of `dx-diagnoses.json`.
#
# What cannot be read from the spec is the SHAPE of a resource -- which
# components a panel carries, in what order, with which qualifiers. That is the
# exporter's structure, not its vocabulary, and it is mirrored here from the
# engine and then held to the seven published golden bundles, resource for
# resource and value for value. `test-conformance-spec.R` is where that happens;
# it is the only reason to believe any of this is right.

# The engine's own resource-URL base. Every entry of a collection Bundle needs a
# `fullUrl` (FHIR rule bdl-15), and `urn:uuid:` may only carry a real RFC 4122
# UUID, so the engine uses deterministic https URLs under this base instead.
.fhir_base <- "https://github.com/ZoliQua/React-Advanced-Odontogram/fhir"

.fdi_system <- "urn:iso:std:iso:3950"
.icdas_system <- "https://www.icdas.org"
.ucum_system <- "http://unitsofmeasure.org"
.icd10_system <- "http://hl7.org/fhir/sid/icd-10"
.observation_category_system <- "http://terminology.hl7.org/CodeSystem/observation-category"

# HL7 FHIR Implementation Guide: Dental Data Exchange, Release 1 - US Realm,
# package hl7.fhir.us.dental-data-exchange#1.0.0 (STU 1, FHIR 4.0.1, generated
# 2021-11-02). Both strings below are quoted from the published IG, not built
# from its URL pattern: `dental-findings` is its only Observation profile, and
# its own definition says it covers "odontogram, periodontal assessment,
# tooth-specific measurement, intraoral or extraoral soft tissue exam, TMJ,
# TMD, or occlusion assessment".
.dde_findings_profile <-
  "http://hl7.org/fhir/us/dental-data-exchange/StructureDefinition/dental-findings"
.dde_category_system <-
  "http://hl7.org/fhir/us/dental-data-exchange/CodeSystem/dental-category"

# The subject every bundle refers to when the caller supplies none. A chart has
# no patient: it is a mouth. The placeholder keeps the bundle valid and says
# plainly that the identity is not in the chart.
.placeholder_patient_id <- "odontogram-subject"

# The ICDAS II score descriptions. The ONE vocabulary in this file that is
# retyped rather than read: ICDAS is an external standard, so its displays are
# not in the engine's own CodeSystem, and the score is a measurement rather than
# an axis value, so it is not in `axes.json` either. Two of the seven appear in
# the golden bundles and are therefore verified; the other five are not, which
# is exactly the situation the rest of this file exists to avoid. (The first
# attempt at this table was wrong in all seven -- the goldens caught it.)
.icdas_displays <- c(
  "0" = "ICDAS 0 \u2014 Sound tooth surface",
  "1" = "ICDAS 1 \u2014 First visual change in enamel",
  "2" = "ICDAS 2 \u2014 Distinct visual change in enamel",
  "3" = "ICDAS 3 \u2014 Localized enamel breakdown",
  "4" = "ICDAS 4 \u2014 Underlying dark shadow from dentine",
  "5" = "ICDAS 5 \u2014 Distinct cavity with visible dentine",
  "6" = "ICDAS 6 \u2014 Extensive distinct cavity with visible dentine"
)

#' The engine's own display for one of its local codes
#'
#' Read from the vendored CodeSystem, which carries every engine-local code the
#' export can emit. Retyping these would put 222 display strings in this file
#' with nothing to check them against -- and the display is not decoration: it
#' is what a human reads when the code means nothing to them.
#'
#' The one code the CodeSystem cannot carry is a host plugin's custom state,
#' whose code is built from a plugin id the engine has never seen. That one is
#' composed the way the engine composes it.
#'
#' @param code An engine-local code.
#' @return Its display, or `NA` when the code is not in the CodeSystem.
#' @noRd
fhir_local_display <- function(code) {
  concepts <- spec_json("terminology/CodeSystem-odontogram.json")[["concept"]]
  for (concept in concepts) {
    if (identical(json_scalar_chr(concept[["code"]]), code)) {
      return(json_scalar_chr(concept[["display"]]))
    }
  }
  NA_character_
}

#' A CodeableConcept for an engine-local code, with the CodeSystem's display
#'
#' @param code An engine-local code.
#' @param display An explicit display, for the one code the CodeSystem cannot
#'   carry; omitted, the CodeSystem's own display is used.
#' @return A CodeableConcept.
#' @noRd
fhir_local_concept <- function(code, display = fhir_local_display(code)) {
  fhir_concept(spec_json("axes.json")[["localSystem"]], code, display)
}

#' An absolute, deterministic resource URL
#'
#' @param resource_type A FHIR resource type.
#' @param id The resource id.
#' @return The `fullUrl` for a bundle entry.
#' @noRd
fhir_full_url <- function(resource_type, id) {
  paste0(.fhir_base, "/", resource_type, "/", id)
}

#' A CodeableConcept with one coding and the display as its text
#'
#' @param system The code system URL.
#' @param code The code.
#' @param display The display, or `NA` for none.
#' @return A CodeableConcept, as a list ready to serialize.
#' @noRd
fhir_concept <- function(system, code, display = NA_character_) {
  coding <- list(system = system, code = code)
  if (!is.na(display)) {
    coding$display <- display
  }
  concept <- list(coding = list(coding))
  if (!is.na(display)) {
    concept$text <- display
  }
  concept
}

#' The CodeableConcept for one value of an axis value group
#'
#' Read from `axes.json`'s `valueGroups`, which is the complete group map --
#' three groups have no axis at all, and a code belonging to several groups has
#' a different display in each, so the per-group map is the only place that can
#' answer this. A value the group does not list is written with itself as its
#' display, which is what the engine does: an unknown value is passed through
#' rather than dropped.
#'
#' @param group A value-group name.
#' @param value A value id.
#' @return A CodeableConcept.
#' @noRd
fhir_value_concept <- function(group, value) {
  spec <- spec_json("axes.json")
  entry <- spec[["valueGroups"]][[group]][[value]]
  if (is.null(entry)) {
    return(fhir_concept(spec[["localSystem"]], value, value))
  }
  fhir_concept(spec[["localSystem"]], json_scalar_chr(entry[["local"]]), json_scalar_chr(entry[["display"]]))
}

#' The CodeableConcept identifying a finding type
#'
#' @param code The engine-local finding code.
#' @param display Its display.
#' @return A CodeableConcept.
#' @noRd
fhir_finding_concept <- function(code, display) {
  fhir_concept(spec_json("axes.json")[["localSystem"]], code, display)
}

#' The per-tooth body site of an Observation
#'
#' @param tooth An ISO 3950 tooth code.
#' @return A CodeableConcept.
#' @noRd
fhir_tooth_body_site <- function(tooth) {
  list(coding = list(list(system = .fdi_system, code = tooth)), text = paste("Tooth", tooth))
}

#' The exam category every Observation carries
#'
#' @return The `category` value.
#' @noRd
fhir_exam_category <- function() {
  list(list(coding = list(list(system = .observation_category_system, code = "exam", display = "Exam"))))
}

#' Assert the Dental Data Exchange profile on every Observation
#'
#' Adds the profile to `meta` and the category coding the profile fixes. The
#' IG's own category is appended to the exam category this package already
#' writes rather than replacing it: the profile fixes a coding that must be
#' present, not the only one that may be.
#'
#' Only Observations are touched. The IG also names profiles for Condition and
#' ServiceRequest, which this package writes, but their canonical URLs were not
#' read from the IG and are not constructed here from the URL pattern of the
#' one that was.
#'
#' @param entries The bundle entries, built.
#' @return The entries, with Observations profiled.
#' @noRd
fhir_assert_dental_profile <- function(entries) {
  lapply(entries, function(entry) {
    resource <- entry$resource
    if (!identical(resource[["resourceType"]], "Observation")) {
      return(entry)
    }
    profiles <- unique(c(
      unlist(resource$meta$profile, use.names = FALSE), .dde_findings_profile
    ))
    resource$meta$profile <- as.list(profiles)
    resource$category <- c(
      resource$category,
      list(list(coding = list(list(
        system = .dde_category_system, code = "dental", display = "Dental"
      ))))
    )
    entry$resource <- resource
    entry
  })
}

#' A per-tooth Observation with nothing in it yet
#'
#' @param subject_ref The bundle's subject reference.
#' @param tooth An ISO 3950 tooth code.
#' @param code The finding CodeableConcept.
#' @return An Observation, as a list ready to serialize.
#' @noRd
fhir_base_observation <- function(subject_ref, tooth, code) {
  list(
    resourceType = "Observation",
    status = "final",
    category = fhir_exam_category(),
    code = code,
    subject = list(reference = subject_ref),
    bodySite = fhir_tooth_body_site(tooth)
  )
}

#' The per-surface components of a scalar map, coded by a value group
#'
#' `radiographicDepth` and `fillingDefect` are per-surface scalar maps rather
#' than axes, and both write the same shape: the surface as the component's
#' code, the value as its `valueCodeableConcept`.
#'
#' @param values The map, as a named list.
#' @param group The value group the entries are coded from.
#' @return A list of components, empty when nothing is charted.
#' @noRd
fhir_surface_components <- function(values, group) {
  if (!is.list(values) || length(values) == 0L) {
    return(list())
  }
  surfaces <- names(values)
  keep <- vapply(surfaces, function(s) !is.na(json_scalar_chr(values[[s]])), logical(1L))
  lapply(surfaces[keep], function(surface) {
    list(
      code = fhir_value_concept("fillingSurfaces", surface),
      valueCodeableConcept = fhir_value_concept(group, json_scalar_chr(values[[surface]]))
    )
  })
}

#' The Observations one axis produces for one tooth
#'
#' @param subject_ref The bundle's subject reference.
#' @param tooth An ISO 3950 tooth code.
#' @param record The tooth record.
#' @param axis One row of [odontogram_axes()].
#' @return A list of Observations, empty when the axis is not charted.
#' @noRd
fhir_axis_observations <- function(subject_ref, tooth, record, axis) {
  raw <- record[[axis$field]]
  finding <- fhir_finding_concept(axis$finding_code, axis$finding_display)

  if (identical(axis$kind, "enum")) {
    value <- json_scalar_chr(raw)
    if (is.na(value) || identical(value, axis$skip_value)) {
      return(list())
    }
    observation <- fhir_base_observation(subject_ref, tooth, finding)
    observation$valueCodeableConcept <- fhir_value_concept(axis$value_group, value)
    return(list(observation))
  }

  if (identical(axis$kind, "boolean")) {
    if (!isTRUE(json_scalar_lgl(raw))) {
      return(list())
    }
    observation <- fhir_base_observation(subject_ref, tooth, finding)
    observation$valueBoolean <- TRUE
    return(list(observation))
  }

  if (identical(axis$kind, "set")) {
    members <- unlist(raw, use.names = FALSE)
    members <- members[is.character(members)]
    if (length(members) == 0L) {
      return(list())
    }
    observation <- fhir_base_observation(subject_ref, tooth, finding)
    observation$component <- lapply(members, function(member) {
      fhir_set_component(record, axis, member)
    })
    return(list(observation))
  }

  if (identical(axis$kind, "restoration")) {
    components <- fhir_restoration_components(record, axis)
    if (length(components) == 0L) {
      return(list())
    }
    observation <- fhir_base_observation(subject_ref, tooth, finding)
    observation$component <- components
    return(list(observation))
  }

  list()
}

#' One component of a `set` axis
#'
#' Plain presence for every set axis but caries, where the unified per-surface
#' severity rides on the component as an integer and a second coding names the
#' scale it is on. The scale is the one thing a reader has to get right: an
#' unfilled surface's score is an ICDAS depth, a filled surface's is a CARS
#' activity grade, and the two are different scales published under different
#' systems. Primary and recurrent caries share one finding code -- the filling's
#' presence is what tells them apart, not a code.
#'
#' @param record The tooth record.
#' @param axis The axis row.
#' @param member The set member.
#' @return A component.
#' @noRd
fhir_set_component <- function(record, axis, member) {
  component <- list(code = fhir_value_concept(axis$value_group, member))
  severity <- if (identical(axis$field, "caries")) record[["cariesSeverity"]] else NULL
  score <- NA_real_
  surface <- NA_character_
  if (is.list(severity)) {
    surface <- sub("^caries-", "", member)
    score <- json_scalar_num(severity[[surface]])
  }
  if (is.na(score)) {
    component$valueBoolean <- TRUE
    return(component)
  }
  component$valueInteger <- score
  filled <- surface %in% names(record[["fillingSurfaceMaterials"]])
  scoring <- if (filled) {
    fhir_local_concept(paste0("cars-", score))$coding[[1L]]
  } else {
    display <- unname(.icdas_displays[as.character(score)])
    list(
      system = .icdas_system,
      code = paste0("ICDAS-", score),
      display = if (is.na(display)) paste("ICDAS", score) else display
    )
  }
  component$code$coding <- c(component$code$coding, list(scoring))
  component
}

#' The per-surface components of the direct-restoration axis
#'
#' The per-surface material map is authoritative when it is present, because it
#' can hold a different material per surface. Only when it is absent does the
#' single material plus the surface list stand in for it.
#'
#' @param record The tooth record.
#' @param axis The axis row.
#' @return A list of components.
#' @noRd
fhir_restoration_components <- function(record, axis) {
  per_surface <- record[["fillingSurfaceMaterials"]]
  pairs <- list()
  if (is.list(per_surface)) {
    for (surface in names(per_surface)) {
      material <- json_scalar_chr(per_surface[[surface]])
      if (!is.na(material) && nzchar(material)) {
        pairs[[length(pairs) + 1L]] <- c(surface, material)
      }
    }
  }
  if (length(pairs) == 0L) {
    material <- json_scalar_chr(record[[axis$field]])
    surfaces <- unlist(record[[axis$surfaces_field]], use.names = FALSE)
    surfaces <- surfaces[is.character(surfaces)]
    if (!is.na(material) && nzchar(material) && !identical(material, axis$skip_value)) {
      for (surface in surfaces) {
        pairs[[length(pairs) + 1L]] <- c(surface, material)
      }
    }
  }
  lapply(pairs, function(pair) {
    list(
      code = fhir_value_concept("fillingSurfaces", pair[[1L]]),
      valueCodeableConcept = fhir_value_concept("fillingMaterial", pair[[2L]])
    )
  })
}

#' The registry-driven half of a bundle
#'
#' Every axis of every tooth, in the specification's axis order, followed by the
#' three per-tooth things that are not axes: the two per-surface scalar maps, the
#' free-text note, and any host plugin's custom state.
#'
#' @param chart An [odontogram_chart()].
#' @param subject_ref The bundle's subject reference.
#' @param own_subject Whether the placeholder Patient should be emitted.
#' @return A list of bundle entries.
#' @noRd
fhir_registry_entries <- function(chart, subject_ref, own_subject) {
  axes <- odontogram_axes()
  entries <- list()
  push <- function(resource, full_url = NULL) {
    entry <- if (is.null(full_url)) list(resource = resource) else list(fullUrl = full_url, resource = resource)
    entries[[length(entries) + 1L]] <<- entry
  }

  if (own_subject) {
    push(
      list(resourceType = "Patient", id = .placeholder_patient_id),
      fhir_full_url("Patient", .placeholder_patient_id)
    )
  }

  if (isTRUE(json_scalar_lgl(chart$globals[["edentulous"]]))) {
    push(list(
      resourceType = "Observation",
      status = "final",
      category = fhir_exam_category(),
      code = fhir_local_concept("edentulous"),
      subject = list(reference = subject_ref),
      valueBoolean = TRUE
    ))
  }

  for (tooth in names(chart$teeth)) {
    record <- chart$teeth[[tooth]]
    site <- iso3950_from_fdi(tooth, record)

    for (i in seq_len(nrow(axes))) {
      for (observation in fhir_axis_observations(subject_ref, site, record, axes[i, ])) {
        push(observation)
      }
    }

    radiographic <- fhir_surface_components(record[["radiographicDepth"]], "radiographicDepth")
    if (length(radiographic) > 0L) {
      observation <- fhir_base_observation(
        subject_ref, site,
        fhir_local_concept("radiographic-caries-depth")
      )
      observation$component <- radiographic
      push(observation)
    }

    defects <- fhir_surface_components(record[["fillingDefect"]], "fillingDefect")
    if (length(defects) > 0L) {
      observation <- fhir_base_observation(
        subject_ref, site,
        fhir_local_concept("filling-defect")
      )
      observation$component <- defects
      push(observation)
    }

    note <- json_scalar_chr(record[["note"]])
    if (!is.na(note) && nzchar(trimws(note))) {
      observation <- fhir_base_observation(
        subject_ref, site, fhir_local_concept("tooth-note")
      )
      observation$note <- list(list(text = note))
      push(observation)
    }

    custom <- record[["customStates"]]
    if (is.list(custom)) {
      for (plugin in names(custom)) {
        value <- unlist(custom[[plugin]], use.names = FALSE)
        if (length(value) != 1L) next
        observation <- fhir_base_observation(
          subject_ref, site,
          fhir_local_concept(
            paste0("custom-state:", plugin), paste0("Custom state: ", plugin)
          )
        )
        if (is.character(value)) {
          observation$valueString <- value
        } else if (is.logical(value)) {
          observation$valueBoolean <- value
        } else if (is.numeric(value)) {
          observation$valueQuantity <- list(value = value)
        } else {
          next
        }
        push(observation)
      }
    }
  }

  entries
}

#' The engine's CodeSystem resource, verbatim
#'
#' Emitted into the bundle so a validator resolves the engine's local codes from
#' the bundle itself. It is the vendored terminology file unchanged -- not
#' rebuilt here -- so the version it carries is the engine release this package
#' is pinned to, which is the honest statement of which code set these codes are.
#'
#' @return A bundle entry.
#' @noRd
fhir_code_system_entry <- function() {
  resource <- spec_json("terminology/CodeSystem-odontogram.json")
  # Its canonical URL is its identity, so that is its `fullUrl` -- not a
  # `/CodeSystem/<id>` URL, which would claim a second identity for it.
  list(fullUrl = json_scalar_chr(resource[["url"]]), resource = resource)
}

#' Give every entry a deterministic id and absolute URL
#'
#' A collection Bundle requires a `fullUrl` on every entry. Entries identified
#' at their source -- the Patient, the CodeSystem, every Condition and
#' ServiceRequest, the case evidence -- already have one and are left alone. The
#' rest derive an id from their own content: the resource type, the tooth in
#' `bodySite` (or `case` for a whole-mouth finding), and the engine-local finding
#' code, falling back to the first coding, which is how a periodontal panel is
#' identified by its LOINC code. A repeated key takes an ordinal suffix.
#'
#' @param entries The bundle entries.
#' @param local_system The engine's own CodeSystem URL.
#' @return The entries, each with an `id` and a `fullUrl`.
#' @noRd
fhir_assign_entry_identities <- function(entries, local_system) {
  seen <- new.env(parent = emptyenv())
  lapply(entries, function(entry) {
    resource <- entry[["resource"]]
    type <- json_scalar_chr(resource[["resourceType"]])
    if (is.na(type)) {
      return(entry)
    }
    full_url <- json_scalar_chr(entry[["fullUrl"]])
    if (!is.na(full_url) && nzchar(full_url)) {
      return(entry)
    }
    id <- json_scalar_chr(resource[["id"]])
    if (is.na(id) || !nzchar(id)) {
      tooth <- json_scalar_chr(resource[["bodySite"]][["coding"]][[1L]][["code"]])
      code <- coding_code(resource[["code"]], local_system)
      if (is.na(code)) {
        code <- json_scalar_chr(resource[["code"]][["coding"]][[1L]][["code"]])
      }
      if (is.na(code)) {
        code <- "finding"
      }
      base <- fhir_sanitize_id(paste0(
        "odontogram-", tolower(type), "-",
        if (is.na(tooth) || !nzchar(tooth)) "case" else tooth, "-", code
      ))
      n <- if (is.null(seen[[base]])) 1L else seen[[base]] + 1L
      assign(base, n, envir = seen)
      id <- if (n == 1L) base else paste0(base, "-", n)
      resource[["id"]] <- id
    }
    list(fullUrl = fhir_full_url(type, id), resource = resource)
  })
}

#' A FHIR id, within the charset the standard allows
#'
#' `[A-Za-z0-9.-]`, 64 characters at most. Capped at 60 so an ordinal suffix can
#' never push a truncated id into a collision with another truncated one.
#'
#' @param raw The id to sanitize.
#' @return A valid FHIR id.
#' @noRd
fhir_sanitize_id <- function(raw) {
  clean <- gsub("[^A-Za-z0-9.-]+", "-", raw)
  clean <- gsub("^-+|-+$", "", clean)
  if (!nzchar(clean)) {
    clean <- "x"
  }
  substr(clean, 1L, 60L)
}


#' The dental Condition resources
#'
#' One per derived diagnosis that has an ICD-10 code. A diagnosis the
#' classification has no code for -- the two peri-implant ones -- is derived and
#' reported by [odontogram_diagnoses()] but emits nothing here: there is nothing
#' to code it with, and a Condition whose `code` names no code is not a
#' Condition.
#'
#' The body site is an ARRAY here, as FHIR declares it on Condition, and carries
#' the tooth alone -- no display and no text. The per-tooth Observations carry a
#' human-readable text on theirs; this deliberately mirrors the engine, which
#' does not.
#'
#' @param chart An [odontogram_chart()].
#' @param subject_ref The bundle's subject reference.
#' @return A list of bundle entries.
#' @noRd
fhir_dental_condition_entries <- function(chart, subject_ref) {
  entries <- list()
  for (derived in dx_derive(chart$teeth)) {
    who <- dx_who_coding(derived$key, derived$detail)
    if (is.null(who)) next
    tooth <- derived$toothNo
    id <- paste0("odontogram-dx-", derived$key, "-", tooth)
    condition <- list(
      resourceType = "Condition",
      id = id,
      code = list(
        coding = list(list(system = .icd10_system, code = who$code, display = who$display)),
        text = who$display
      ),
      subject = list(reference = subject_ref),
      bodySite = list(list(coding = list(list(
        system = .fdi_system,
        code = iso3950_from_fdi(tooth, chart$teeth[[tooth]])
      ))))
    )
    entries[[length(entries) + 1L]] <- list(
      fullUrl = fhir_full_url("Condition", id), resource = condition
    )
  }
  entries
}

#' The case-level Condition resources
#'
#' Patient-level rather than tooth-linked, so none of them carries a tooth body
#' site. A laterality other than `"unspecified"` rides on a body site of its own,
#' and is dropped on a key the catalog marks as not lateralizable -- "left
#' bruxism" is not a finding.
#'
#' @param chart An [odontogram_chart()].
#' @param subject_ref The bundle's subject reference.
#' @return A list of bundle entries, in the catalog's own key order.
#' @noRd
fhir_case_condition_entries <- function(chart, subject_ref) {
  catalog <- dx_spec()[["caseConditions"]]
  authored <- if (is.list(chart$case)) chart$case[["caseConditions"]] else NULL
  if (!is.list(authored)) {
    return(list())
  }
  valid <- unlist(catalog[["laterality"]], use.names = FALSE)
  codes <- catalog[["codes"]]

  entries <- list()
  for (key in names(codes)) {
    raw <- json_scalar_chr(authored[[key]])
    if (is.na(raw) || !(raw %in% valid)) next
    entry <- codes[[key]]
    lateralizable <- isTRUE(json_scalar_lgl(entry[["lateralizable"]]))
    laterality <- if (lateralizable) raw else "unspecified"

    id <- paste0("odontogram-case-", key)
    condition <- list(
      resourceType = "Condition",
      id = id,
      code = list(
        coding = list(list(
          system = .icd10_system,
          code = json_scalar_chr(entry[["icd10"]]),
          display = json_scalar_chr(entry[["icd10Display"]])
        )),
        text = json_scalar_chr(entry[["icd10Display"]])
      ),
      subject = list(reference = subject_ref)
    )
    if (!identical(laterality, "unspecified")) {
      condition$bodySite <- list(list(coding = list(
        fhir_local_concept(paste0("laterality:", laterality))$coding[[1L]]
      )))
    }
    entries[[length(entries) + 1L]] <- list(
      fullUrl = fhir_full_url("Condition", id), resource = condition
    )
  }
  entries
}

#' The planned-intervention ServiceRequests
#'
#' @section Why these axes and no others:
#' A plan chart can differ from the status chart on a diagnosis or a measurement
#' too -- the pulp is normal again after root-canal treatment, the pocket is
#' shallower. Those are expected OUTCOMES of some service, not services
#' themselves, and a request asking for "pulp: normal" would be nonsense. Only
#' the interventions the specification lists as plan services are emitted.
#'
#' @section Why the code is a state and not a procedure:
#' The code is the intended clinical STATE -- the engine's own axis-value
#' concept, the same coding the status export writes for that value. Dental
#' procedure nomenclatures are either proprietary and single-country or unmapped
#' here, and an invented procedure code would be worse than an honest state code.
#'
#' A flag switched OFF in the plan, or a value cleared back to its default,
#' emits nothing: an intention withdrawn has no service to request.
#'
#' @param chart An [odontogram_chart()].
#' @param subject_ref The bundle's subject reference.
#' @return A list of bundle entries.
#' @noRd
fhir_plan_entries <- function(chart, subject_ref) {
  if (!is.list(chart$plan) || length(chart$plan) == 0L) {
    return(list())
  }
  axes <- odontogram_axes()
  axes <- axes[axes$plan_service, , drop = FALSE]
  entries <- list()

  for (tooth_no in perio_teeth_in_order()) {
    tooth <- as.character(tooth_no)
    was <- chart$teeth[[tooth]]
    now <- chart$plan[[tooth]]
    if (!is.list(was)) was <- list()
    if (!is.list(now)) now <- list()

    for (i in seq_len(nrow(axes))) {
      axis <- axes[i, ]
      before <- was[[axis$field]]
      after <- now[[axis$field]]

      if (identical(axis$kind, "boolean")) {
        if (!isTRUE(json_scalar_lgl(after)) || isTRUE(json_scalar_lgl(before))) next
        code <- fhir_finding_concept(axis$finding_code, axis$finding_display)
        note <- paste0(axis$finding_display, ": planned")
      } else {
        target <- json_scalar_chr(after)
        was_value <- json_scalar_chr(before)
        if (is.na(target)) target <- ""
        if (is.na(was_value)) was_value <- ""
        if (identical(target, was_value)) next
        if (!nzchar(target) || identical(target, axis$skip_value)) next
        code <- fhir_value_concept(axis$value_group, target)
        note <- paste0(
          axis$finding_display, ": ",
          fhir_plan_display(axis$value_group, was_value), " \u2192 ",
          fhir_plan_display(axis$value_group, target)
        )
      }

      id <- paste0("odontogram-plan-", axis$axis, "-", tooth)
      request <- list(
        resourceType = "ServiceRequest",
        id = id,
        status = "active",
        intent = "plan",
        code = code,
        subject = list(reference = subject_ref),
        bodySite = list(list(coding = list(list(
          system = .fdi_system, code = iso3950_from_fdi(tooth, now)
        )))),
        note = list(list(text = note))
      )
      entries[[length(entries) + 1L]] <- list(
        fullUrl = fhir_full_url("ServiceRequest", id), resource = request
      )
    }
  }
  entries
}

#' An axis value's display for the human-readable plan note
#'
#' An empty value reads as `"none"` -- the note describes a transition, and the
#' absence of a finding is one of its two ends. A value the group does not list
#' reads as itself.
#'
#' @param group The axis's value group.
#' @param value A value id, possibly empty.
#' @return The display text.
#' @noRd
fhir_plan_display <- function(group, value) {
  if (!nzchar(value)) {
    return("none")
  }
  entry <- spec_json("axes.json")[["valueGroups"]][[group]][[value]]
  if (is.null(entry)) value else json_scalar_chr(entry[["display"]])
}

#' Write a chart as a HL7 FHIR R4 bundle
#'
#' The inverse of [read_fhir()]: a chart becomes a `collection` Bundle of
#' `Observation`, `Condition` and `ServiceRequest` resources, reproducing what
#' the React Advanced Odontogram engine's own exporter produces for the same
#' chart -- resource for resource and value for value, which the package's
#' conformance tests assert against the engine's seven published golden bundles.
#'
#' @section What the bundle contains:
#' One `Observation` per charted axis per tooth, carrying the finding's code and
#' its value; one periodontal panel `Observation` per tooth with periodontal
#' measurements; a `Condition` for each derived dental diagnosis and each
#' authored case condition; the 2017 periodontal `Condition` with the risk
#' factors it cites; and -- when the chart carries a plan -- one
#' `ServiceRequest` per planned intervention. The engine's own `CodeSystem`
#' resource is embedded, so a validator resolves the engine's local codes from
#' the bundle itself.
#'
#' @section The subject:
#' A chart has no patient: it is a mouth. With no `subject`, the bundle refers to
#' a placeholder `Patient` that it also contains, which keeps it valid and says
#' plainly that the identity is not in the chart. Pass `subject` to point every
#' resource at a real patient instead, as an absolute reference or a relative one
#' (`"Patient/123"`); the placeholder is then not emitted.
#'
#' @section Asserting the Dental Data Exchange profile:
#' By default this writes plain FHIR R4 and claims conformance to no
#' implementation guide, which is the honest default: a resource that names a
#' profile is asserting it satisfies every requirement of that profile.
#'
#' `profile = "dental-data-exchange"` adds, to every Observation, the canonical
#' URL of the Dental Finding profile from the HL7 FHIR Implementation Guide
#' Dental Data Exchange, Release 1 - US Realm (STU 1, version 1.0.0, FHIR
#' 4.0.1) and the `dental` category coding that profile fixes. That profile's
#' own definition covers "odontogram, periodontal assessment, tooth-specific
#' measurement", so these Observations are within its intended scope, and its
#' required binding of `Observation.code` to LOINC is one this package already
#' satisfies.
#'
#' What it has NOT done is validate the bundle against the profile's published
#' StructureDefinition. The profile declares four mandatory and nine
#' must-support elements; the category coding and the LOINC binding are met
#' here, and the rest is unverified. Run the official FHIR validator against
#' the IG package before relying on the assertion. The IG also names profiles
#' for Condition and ServiceRequest, which this package writes; their canonical
#' URLs were not read from the IG, so they are not asserted and are not
#' guessed from the pattern of the one that was.
#'
#' @section What this does not write:
#' SNOMED CT codings, national coding packs and the ICD-10-CM refinements are
#' export options of the engine that are off by default and absent from every
#' published fixture, so they are not written here either. Suppuration on probing
#' is charted by the engine and exported by nothing, so it does not appear.
#'
#' @param chart An [odontogram_chart()].
#' @param path A file to write to. `NULL` (the default) returns the JSON as a
#'   string instead.
#' @param pretty Whether to indent the JSON.
#' @param subject A reference to the patient every resource is about, or `NULL`
#'   for the placeholder described above.
#' @param code_system Whether to embed the engine's `CodeSystem` resource.
#' @param profile Whether to assert a published implementation guide on the
#'   Observations. `"none"` writes plain FHIR R4; `"dental-data-exchange"`
#'   asserts the US Realm Dental Data Exchange profile described below.
#'   Leave this `TRUE` unless the receiving system already holds that code
#'   system: without it the engine's local codes resolve to nothing.
#'
#' @return The JSON string when `path` is `NULL`, otherwise `path`, invisibly.
#'
#' @examples
#' # A carious tooth that the plan says will be crowned.
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},
#'     "teeth":{"16":{"caries":["caries-occlusal"],"cariesSeverity":{"occlusal":5}}},
#'     "plan":{"16":{"restorationType":"crown"}}}'
#' )
#' bundle <- jsonlite::fromJSON(write_fhir(chart), simplifyVector = FALSE)
#' vapply(bundle$entry, function(e) e$resource$resourceType, character(1))
#'
#' # What the plan asks for, in words:
#' requests <- Filter(
#'   function(e) identical(e$resource$resourceType, "ServiceRequest"),
#'   bundle$entry
#' )
#' vapply(requests, function(e) e$resource$note[[1]]$text, character(1))
#'
#' @seealso [read_fhir()] to read one back, [write_odontogram()] for the
#'   engine's own JSON format.
#' @export
write_fhir <- function(chart, path = NULL, pretty = FALSE, subject = NULL,
                       code_system = TRUE,
                       profile = c("none", "dental-data-exchange")) {
  stop_if_not_chart(chart)
  profile <- match.arg(profile)
  if (!is.null(subject) && (!is.character(subject) || length(subject) != 1L || !nzchar(subject))) {
    stop("`subject` must be a single non-empty reference string, or NULL.", call. = FALSE)
  }
  own_subject <- is.null(subject)
  subject_ref <- if (own_subject) {
    fhir_full_url("Patient", .placeholder_patient_id)
  } else {
    subject
  }

  # The build order is the engine's, and it decides the entry order: the
  # registry Observations, then the periodontal panels, then the periodontal
  # Condition with its evidence, then the dental and case Conditions, then the
  # plan.
  entries <- c(
    fhir_registry_entries(chart, subject_ref, own_subject),
    fhir_perio_entries(chart, subject_ref),
    fhir_perio_condition_entries(chart, subject_ref),
    fhir_dental_condition_entries(chart, subject_ref),
    fhir_case_condition_entries(chart, subject_ref),
    fhir_plan_entries(chart, subject_ref)
  )

  if (code_system) {
    # Spliced in after the Patient rather than appended, so the code system a
    # reader needs is near the front of the bundle instead of behind every
    # finding in the mouth.
    at <- if (own_subject) 1L else 0L
    entries <- append(entries, list(fhir_code_system_entry()), after = at)
  }

  entries <- fhir_assign_entry_identities(entries, spec_json("axes.json")[["localSystem"]])

  if (identical(profile, "dental-data-exchange")) {
    entries <- fhir_assert_dental_profile(entries)
  }

  bundle <- list(resourceType = "Bundle", type = "collection", entry = entries)
  json <- jsonlite::toJSON(
    bundle,
    auto_unbox = TRUE, pretty = pretty, null = "null", na = "null", digits = NA
  )
  if (is.null(path)) {
    return(as.character(json))
  }
  writeLines(as.character(json), path, useBytes = TRUE)
  invisible(path)
}
