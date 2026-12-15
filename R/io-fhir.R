# Reading HL7 FHIR R4 bundles the engine exports.
#
# What maps to what is read from the specification: `axes.json` publishes, per
# axis, the finding code the exporter writes into `Observation.code` and the
# value codes it writes into `valueCodeableConcept`. So the whole mapping from
# an Observation to a payload field is a lookup in the vendored registry, not a
# table maintained here.
#
# Two links are NOT published and are inferred from the conformance goldens, and
# both are marked as such below: where an Observation's components write their
# values, and how a primary tooth's ISO 3950 number maps back to the permanent
# slot the payload keys it under.

# The payload field an axis's Observation components write into. The axis
# registry publishes the finding and value codes but not this, so it is a short
# explicit list rather than a derivation -- `test-io-fhir.R` asserts every entry
# names a field the payload schema really has, and that no axis exercised by the
# conformance goldens is missing from it.
.fhir_component_targets <- list(
  # `caries` components are surfaces carrying an ICDAS severity as valueInteger.
  caries = list(field = "cariesSeverity", key = "surface", value = "integer"),
  # `fillingMaterial` components are surfaces carrying the material as a coding.
  fillingMaterial = list(field = "fillingSurfaceMaterials", key = "verbatim", value = "code")
)

#' Read a FHIR R4 bundle
#'
#' Reads a HL7 FHIR R4 bundle exported by the React Advanced Odontogram engine
#' and returns it as an [odontogram_chart()]. This is what makes the package
#' usable against a FHIR server rather than only against the engine's own files.
#'
#' @section What is read and what is not:
#' Observations carry the charted findings and are what a chart is rebuilt
#' from. Conditions are *derived* diagnoses -- the engine computes them from the
#' findings on export -- so reading them back would duplicate what the findings
#' already say, and they are ignored, as the engine's own importer ignores them.
#' The Patient, CodeSystem and ValueSet entries are context, not data.
#'
#' Any Observation whose finding code is not in the vendored axis registry is
#' reported rather than dropped quietly: a code this package does not know is
#' either a newer engine's or another system's, and both are worth knowing about.
#'
#' @section Primary teeth:
#' The exporter renumbers a tooth charted as primary to its ISO 3950 primary
#' number -- tooth 14 charted as `milktooth` leaves as body site 54 -- because
#' that is what the number means outside the chart. The payload keys every tooth
#' under its permanent slot, so a primary body site is mapped back on the way
#' in. A body site that is neither a permanent nor a valid primary number is
#' passed through unchanged and then dropped by [odontogram_chart()], which is
#' what the specification requires of a reader.
#'
#' @param x A path to a JSON file, the JSON text itself, or an already-parsed
#'   bundle as a list -- which is what a FHIR client will hand you.
#' @param validate What to do when the rebuilt document disagrees with the
#'   published payload schema: `"warn"` (the default), `"error"` or `"none"`.
#'   See [odontogram_chart()].
#'
#' @return An [odontogram_chart()].
#'
#' @examples
#' bundle <- spec_json("conformance/fhir-golden.json")[[3]]$bundle
#' read_fhir(bundle)
#'
#' @seealso [read_odontogram()] for the engine's own document format.
#' @export
read_fhir <- function(x, validate = c("warn", "error", "none")) {
  validate <- match.arg(validate)

  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    if (file.exists(x)) {
      source <- x
      bundle <- jsonlite::fromJSON(x, simplifyVector = FALSE)
    } else if (startsWith(trimws(x), "{")) {
      source <- "<fhir>"
      bundle <- jsonlite::fromJSON(x, simplifyVector = FALSE)
    } else {
      stop(
        "`x` is neither a readable file nor JSON text (JSON text begins with an opening brace).",
        call. = FALSE
      )
    }
  } else if (is.list(x)) {
    source <- "<bundle>"
    bundle <- x
  } else {
    stop("`x` must be a path, a JSON string, or a parsed bundle.", call. = FALSE)
  }

  if (!identical(unlist(bundle$resourceType, use.names = FALSE), "Bundle")) {
    stop(
      sprintf(
        "%s is not a FHIR Bundle (its resourceType is %s).",
        source,
        if (is.null(bundle$resourceType)) "absent" else sQuote(bundle$resourceType[[1L]])
      ),
      call. = FALSE
    )
  }

  parsed <- fhir_to_payload(bundle)
  if (length(parsed$unmapped)) {
    warning(
      sprintf(
        "%s carries %d finding code%s this specification (engine %s) does not declare, ignored: %s",
        source, length(parsed$unmapped),
        if (length(parsed$unmapped) == 1L) "" else "s",
        spec_info()$engine$version,
        paste(parsed$unmapped, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  odontogram_chart(parsed$document, validate = validate, source = source)
}

#' Rebuild a payload document from a bundle's Observations
#'
#' @param bundle A parsed FHIR Bundle.
#' @return A list with `document` and `unmapped` (the finding codes that are not
#'   in the vendored axis registry).
#' @noRd
fhir_to_payload <- function(bundle) {
  axes <- odontogram_axes()
  local_system <- spec_json("axes.json")$localSystem

  globals <- list()
  teeth <- list()
  unmapped <- character()

  for (entry in bundle$entry) {
    resource <- entry$resource
    if (!identical(unlist(resource$resourceType, use.names = FALSE), "Observation")) {
      next
    }
    finding <- coding_code(resource$code, local_system)
    if (is.na(finding)) {
      next
    }
    site <- coding_code(resource$bodySite, "urn:iso:std:iso:3950")

    if (is.na(site)) {
      # A chart-wide finding. `edentulous` is the only GLOBAL one the engine
      # exports; the periodontal path's patient-level evidence is also
      # chart-wide and also locally coded, but belongs to the case block, which
      # `fhir_read_perio()` reads below -- reporting it here would name a code
      # this package does in fact understand. Anything else is from a system it
      # does not.
      if (identical(finding, "edentulous")) {
        globals$edentulous <- isTRUE(resource$valueBoolean[[1L]])
      } else if (!finding %in% .perio_case_evidence_codes) {
        unmapped <- c(unmapped, finding)
      }
      next
    }

    row <- match(finding, axes$finding_code)
    if (is.na(row)) {
      unmapped <- c(unmapped, finding)
      next
    }

    tooth <- fdi_from_iso3950(site)
    record <- if (is.null(teeth[[tooth]])) list() else teeth[[tooth]]
    record <- fhir_apply_finding(record, resource, axes[row, ], local_system)
    teeth[[tooth]] <- record
  }

  # The periodontal record is read in a SECOND pass over the same entries, after
  # every registry axis is in place. That is the engine's own order, and it is
  # what puts `perio` and the graded indices after the axis fields on a tooth
  # record rather than interleaved with them.
  perio <- fhir_read_perio(bundle, teeth)
  teeth <- perio$teeth

  document <- list(
    # The engine's FHIR importer stamps an imported chart with a payload version
    # hard-coded in its own source; this package reports the contract it was
    # actually read against.
    version = spec_json("axes.json")$payloadVersion,
    globals = globals,
    # Not bundle-encounter order: the engine's importer builds a JavaScript
    # object keyed by tooth number, and such an object iterates in ascending
    # numeric order however its keys were inserted. The published round-trip
    # golden records exactly that, so reproducing it is reproducing the
    # contract rather than tidying the output. See `engine_tooth_order()`.
    teeth = engine_tooth_order(teeth)
  )
  if (length(perio$case)) {
    document$case <- perio$case
  }
  # The same empty-container ambiguity as on the way out: an empty `globals` or
  # `teeth` has to be an object, and the schema is what says so.
  document <- schema_shape_json(document, spec_json("payload.schema.json"))
  list(document = document, unmapped = unique(unmapped))
}

#' Write one Observation's finding into a tooth record
#'
#' @param record The tooth record so far.
#' @param resource The Observation.
#' @param axis One row of [odontogram_axes()].
#' @param local_system The engine's own CodeSystem URL.
#' @return The tooth record with the finding applied.
#' @noRd
fhir_apply_finding <- function(record, resource, axis, local_system) {
  field <- axis$field
  switch(axis$kind,
    boolean = {
      if (isTRUE(resource$valueBoolean[[1L]])) {
        record[[field]] <- TRUE
      }
    },
    enum = {
      value <- coding_code(resource$valueCodeableConcept, local_system)
      if (!is.na(value)) {
        record[[field]] <- value
      }
    },
    {
      # `set` and `restoration` both carry their detail in components. The
      # members are collected before anything is written, so that the set
      # itself is keyed into the record before its per-surface detail -- the
      # order the engine's own importer produces.
      target <- .fhir_component_targets[[axis$axis]]
      members <- character()
      detail <- if (is.null(target) || is.null(record[[target$field]])) {
        list()
      } else {
        record[[target$field]]
      }
      for (component in resource$component) {
        code <- coding_code(component$code, local_system)
        if (is.na(code)) {
          next
        }
        members <- c(members, code)
        if (is.null(target)) {
          next
        }
        key <- if (identical(target$key, "surface")) {
          sub(paste0("^", axis$axis, "-"), "", code)
        } else {
          code
        }
        value <- if (identical(target$value, "integer")) {
          component$valueInteger[[1L]]
        } else {
          coding_code(component$valueCodeableConcept, local_system)
        }
        if (is.null(value) || (length(value) == 1L && is.na(value))) {
          next
        }
        detail[[key]] <- value
      }
      if (identical(axis$kind, "set") && length(members)) {
        record[[field]] <- as.list(members)
      }
      if (!is.null(target) && length(detail)) {
        record[target$field] <- list(detail)
      }
    }
  )
  record
}

#' The code of a coding in a given system
#'
#' @param concept A parsed CodeableConcept, or a list of them.
#' @param system The coding system to look for.
#' @return The code, or `NA_character_` when the concept carries none from that
#'   system.
#' @noRd
coding_code <- function(concept, system) {
  if (is.null(concept)) {
    return(NA_character_)
  }
  # `Condition.bodySite` is a list of CodeableConcepts while
  # `Observation.bodySite` is one; accept either shape.
  concepts <- if (is.null(names(concept))) concept else list(concept)
  for (one in concepts) {
    for (coding in one$coding) {
      if (identical(unlist(coding$system, use.names = FALSE), system)) {
        return(as.character(coding$code)[[1L]])
      }
    }
  }
  NA_character_
}

#' The ISO 3950 body-site code for a tooth
#'
#' The payload keys every tooth under its permanent slot, including one charted
#' as primary. Outside the chart the number means what it says, so a primary
#' tooth leaves under its own quadrant: tooth 14 charted as `milktooth` is body
#' site 54. Only positions 1-5 have a primary equivalent; a primary molar slot
#' (6-8) has none and keeps the permanent number.
#'
#' @param tooth The payload's tooth key.
#' @param record The tooth record.
#' @return The body-site code to write.
#' @noRd
iso3950_from_fdi <- function(tooth, record) {
  if (length(tooth) != 1L) {
    return(vapply(seq_along(tooth), function(i) iso3950_from_fdi(tooth[[i]], record[[tooth[[i]]]]), character(1L)))
  }
  if (!identical(json_scalar_chr(record[["toothSelection"]]), "milktooth")) {
    return(tooth)
  }
  if (!grepl("^[1-4][1-5]$", tooth)) {
    return(tooth)
  }
  paste0(as.integer(substr(tooth, 1L, 1L)) + 4L, substr(tooth, 2L, 2L))
}

#' The permanent tooth slot an ISO 3950 number is charted under
#'
#' The payload keys every tooth under its permanent slot, including a tooth
#' charted as primary, while ISO 3950 numbers a primary tooth in quadrants 5-8.
#' A valid primary number is therefore mapped back to its successor's slot --
#' 54 to 14 -- and anything else is passed through unchanged, to be dropped by
#' [odontogram_chart()] rather than renumbered into a tooth it is not.
#'
#' @param site An ISO 3950 tooth code.
#' @return The payload's tooth key.
#' @noRd
fdi_from_iso3950 <- function(site) {
  if (grepl("^[5-8][1-5]$", site)) {
    return(paste0(
      as.integer(substr(site, 1L, 1L)) - 4L,
      substr(site, 2L, 2L)
    ))
  }
  site
}
