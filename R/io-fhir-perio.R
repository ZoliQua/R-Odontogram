# Reading the periodontal half of a FHIR R4 bundle.
#
# Kept apart from `io-fhir.R` for the same reason the engine keeps
# `importPerio.ts` apart from its registry importer: the periodontal record is
# not an axis. Every other finding is one Observation coded from the published
# axis registry, and reading it is a registry lookup. The periodontal record is
# ONE panel Observation per tooth whose components carry six probing sites, four
# furcation entrances, four plaque surfaces and five graded indices, none of
# which the registry describes -- plus three patient-level evidence Observations
# that are not per-tooth at all.
#
# NONE of the codes below are published in `axes.json`, which carries the axis
# vocabulary and not the FHIR wire format for the bespoke perio path. They are
# read from the conformance goldens, and `test-io-fhir.R` asserts that every one
# of them actually occurs there -- so a code that stops being used, or one
# mistyped here, fails by name instead of silently importing nothing.

.loinc_system <- "http://loinc.org"

# The LOINC codes the engine's periodontal exporter writes.
.loinc_perio <- list(
  panel = "74029-0",       # periodontal-panel Observation, one per charted tooth
  pd = "32910-2",          # probing depth, per site
  recession = "32911-0",   # recession, per site, emitted ONLY when the margin is positive
  cal = "32912-8",         # clinical attachment level, per site, always derived
  furcation = "34015-8",   # Glickman grade, per entrance
  smoking = "72166-2",     # tobacco smoking status (case evidence)
  hba1c = "4548-4"         # HbA1c (case evidence)
)

# The R4 backport extension the per-component tooth/site qualifier rides on.
# R5's `component.bodySite` is illegal on an R4 bundle, so the engine carries the
# qualifier as an extension with this canonical URL.
.component_bodysite_url <-
  "http://hl7.org/fhir/5.0/StructureDefinition/extension-Observation.component.bodySite"

# The engine's own local component codes: the measures with no LOINC code of
# their own. BOP has no per-site LOINC, the O'Leary plaque record has no verified
# one, and the four graded indices (Silness-Löe, Löe-Silness and the two
# Mombelli peri-implant indices) have none at all.
.local_perio_components <- list(
  `perio-bop` = list(kind = "site-flag", field = "bop"),
  `plaque-surface` = list(kind = "surface-flag", field = "plaque"),
  `keratinized-gingiva-width` = list(kind = "tooth-mm", field = "kg"),
  `plaque-index-silness-loe` = list(kind = "surface-grade", field = "pi"),
  `gingival-index-loe-silness` = list(kind = "surface-grade", field = "gi"),
  `mod-plaque-index-mombelli` = list(kind = "surface-grade", field = "mpi"),
  `mod-bleeding-index-mombelli` = list(kind = "surface-grade", field = "mbi")
)

# The four surfaces the plaque record and every graded index use. The same four
# names as the furcation entrances, but a separate value set: the entrances are
# filtered by tooth position (`furcationEntrances()` in the engine) and these are
# not, so a tooth can carry a plaque surface where it has no entrance.
.perio_index_surfaces <- c("mesial", "distal", "buccal", "lingual")

# An Observation whose status says it must not be read as a measurement. The
# engine's own export always writes `final`; a missing status is accepted, and
# only these two explicit values are refused.
.rejected_obs_status <- c("entered-in-error", "cancelled")

#' Read the periodontal panels and the case evidence of a bundle
#'
#' The inverse of the engine's `appendPerioObservations` and its evidence
#' Observations. Called after the registry pass, which is why `teeth` comes in
#' and goes out: a tooth that already carries, say, a mobility grade gets its
#' periodontal record added to the record that is already there, in the key
#' order the engine's own importer produces (registry axes first, then `perio`,
#' `furcation`, `plaque`, `pi`, `gi`, `mpi`, `mbi`, `kg`).
#'
#' @section What cannot come back:
#' Suppuration is never exported, so it can never be imported -- a site that was
#' suppurating when the chart was written comes back without it. The gingival
#' margin is reconstructed from CAL (`gm = cal - pd`), which is exported for
#' every charted site, rather than from the recession component, which is
#' emitted only for a positive margin: that is what lets a pseudopocket
#' (negative margin) survive. A reconstructed margin of 0 cannot be told apart
#' from a measured one, so it is omitted rather than written back as a measured
#' zero -- the engine treats the two identically (`CAL = pd + (gm ?? 0)`).
#'
#' @param bundle A parsed FHIR Bundle.
#' @param teeth The tooth records the registry pass produced.
#' @return A list with `teeth` and `case`.
#' @noRd
fhir_read_perio <- function(bundle, teeth) {
  case <- list()

  for (entry in bundle$entry) {
    resource <- entry$resource
    if (!identical(json_scalar_chr(resource$resourceType), "Observation")) {
      next
    }
    status <- json_scalar_chr(resource$status)
    if (!is.na(status) && status %in% .rejected_obs_status) {
      next
    }

    local_system <- spec_json("axes.json")$localSystem
    loinc <- coding_code(resource$code, .loinc_system)

    # --- patient-level evidence, read into the case block ---
    if (identical(loinc, .loinc_perio$smoking)) {
      case <- fhir_read_smoking(resource, case, local_system)
      next
    }
    if (identical(coding_code(resource$code, local_system), "diabetes-status")) {
      value <- coding_code(resource$valueCodeableConcept, local_system)
      if (!is.na(value)) {
        case$diabetesStatus <- sub("^diabetes-", "", value)
      }
      next
    }
    if (identical(loinc, .loinc_perio$hba1c)) {
      value <- hba1c_percent(resource$valueQuantity)
      if (!is.na(value)) {
        case$hba1c <- value
      }
      next
    }

    # --- the per-tooth periodontal panel ---
    if (!identical(loinc, .loinc_perio$panel)) {
      next
    }
    site <- coding_code(resource$bodySite, "urn:iso:std:iso:3950")
    if (is.na(site)) {
      next
    }
    tooth <- fdi_from_iso3950(site)
    parsed <- fhir_parse_perio_panel(resource, local_system)
    if (!perio_panel_has_anything(parsed)) {
      # A panel with nothing readable creates no tooth record: an empty record
      # would claim the tooth was charted when nothing about it came through.
      next
    }
    record <- if (is.null(teeth[[tooth]])) list() else teeth[[tooth]]
    teeth[[tooth]] <- perio_apply_panel(record, parsed)
  }

  list(teeth = teeth, case = case)
}

#' Read the smoking-status Observation and the daily count riding on it
#' @noRd
fhir_read_smoking <- function(resource, case, local_system) {
  value <- coding_code(resource$valueCodeableConcept, local_system)
  if (!is.na(value) && startsWith(value, "smoking-")) {
    status <- sub("^smoking-", "", value)
    if (status %in% c("never", "former", "current")) {
      case$smokingStatus <- status
    }
  }
  # The count is a component on the status it qualifies, not an Observation of
  # its own -- it is meaningless without the status.
  for (component in resource$component) {
    if (!identical(coding_code(component$code, local_system), "cigarettes-per-day")) {
      next
    }
    count <- json_scalar_num(component$valueInteger)
    if (!is.na(count) && count == trunc(count)) {
      case$cigarettesPerDay <- as.integer(count)
    }
  }
  case
}

#' Pull every periodontal measure out of one panel Observation's components
#'
#' Returns the measures raw -- probing depths, CAL and recession still separate
#' -- because the gingival margin is derived from them and the derivation needs
#' all three. `perio_apply_panel()` does that and shapes the record.
#'
#' @noRd
fhir_parse_perio_panel <- function(resource, local_system) {
  out <- list(
    pd = list(), cal = list(), recession = list(), bop = character(),
    furcation = list(), plaque = character(),
    pi = list(), gi = list(), mpi = list(), mbi = list(), kg = NA_real_
  )

  for (component in resource$component) {
    # Millimetre readings are ROUNDED to the engine's integer scale. A chart
    # probed in half millimetres is a real thing, and forwarding 3.5 verbatim
    # makes the engine reject the site -- which takes its margin and its
    # bleeding with it, because a site has no parts without a depth.
    quantity <- json_scalar_num(component$valueQuantity$value)
    graded <- json_scalar_num(component$valueInteger)
    loinc <- coding_code(component$code, .loinc_system)

    if (!is.na(loinc) && loinc %in% c(.loinc_perio$pd, .loinc_perio$cal, .loinc_perio$recession)) {
      site <- component_qualifier(component, "perio-site:")
      if (!is.na(site) && site %in% .perio_sites && !is.na(quantity)) {
        field <- names(which(unlist(.loinc_perio[c("pd", "cal", "recession")]) == loinc))[[1L]]
        out[[field]][[site]] <- as.integer(round(quantity))
      }
      next
    }
    if (identical(loinc, .loinc_perio$furcation)) {
      entrance <- component_qualifier(component, "furcation-entrance:")
      if (!is.na(entrance) && entrance %in% .perio_index_surfaces && !is.na(graded)) {
        out$furcation[[entrance]] <- as.integer(graded)
      }
      next
    }

    local <- coding_code(component$code, local_system)
    spec <- if (is.na(local)) NULL else .local_perio_components[[local]]
    if (is.null(spec)) {
      next
    }
    if (identical(spec$kind, "tooth-mm")) {
      if (!is.na(quantity)) out$kg <- round(quantity)
      next
    }
    if (identical(spec$kind, "site-flag")) {
      site <- component_qualifier(component, "perio-site:")
      if (!is.na(site) && site %in% .perio_sites && isTRUE(json_scalar_lgl(component$valueBoolean))) {
        out[[spec$field]] <- c(out[[spec$field]], site)
      }
      next
    }
    surface <- component_qualifier(component, "plaque-surface:")
    if (is.na(surface) || !surface %in% .perio_index_surfaces) {
      next
    }
    if (identical(spec$kind, "surface-flag")) {
      if (isTRUE(json_scalar_lgl(component$valueBoolean))) {
        out[[spec$field]] <- c(out[[spec$field]], surface)
      }
    } else if (!is.na(graded)) {
      out[[spec$field]][[surface]] <- as.integer(graded)
    }
  }

  out
}

#' Whether a parsed panel carries anything worth a tooth record
#' @noRd
perio_panel_has_anything <- function(parsed) {
  length(parsed$pd) > 0L || length(parsed$furcation) > 0L || length(parsed$plaque) > 0L ||
    length(parsed$pi) > 0L || length(parsed$gi) > 0L ||
    length(parsed$mpi) > 0L || length(parsed$mbi) > 0L || !is.na(parsed$kg)
}

#' Shape a parsed panel into a tooth record, merging into what is already there
#'
#' The merge is for foreign bundles. The engine writes one panel per tooth, but
#' nothing in FHIR stops an exporter from splitting a tooth across several --
#' one per site, or one per index group -- and overwriting would then keep only
#' the last panel's measures.
#'
#' @noRd
perio_apply_panel <- function(record, parsed) {
  sites <- .perio_sites[.perio_sites %in% names(parsed$pd)]

  if (length(sites)) {
    previous <- if (is.list(record$perio)) record$perio else list()
    previous_map <- function(key) if (is.list(previous[[key]])) previous[[key]] else list()

    margins <- list()
    for (site in sites) {
      # CAL first: it is exported for every charted site and carries the sign,
      # so a pseudopocket survives. The recession component is the fallback and
      # can only ever be positive.
      value <- if (!is.null(parsed$cal[[site]])) {
        parsed$cal[[site]] - parsed$pd[[site]]
      } else if (!is.null(parsed$recession[[site]])) {
        parsed$recession[[site]]
      } else {
        NULL
      }
      if (!is.null(value) && value != 0L) {
        margins[[site]] <- as.integer(value)
      }
    }

    perio <- list(pd = utils::modifyList(previous_map("pd"), parsed$pd[sites]))
    merged_margins <- utils::modifyList(previous_map("gm"), margins)
    if (length(merged_margins)) {
      perio$gm <- merged_margins
    }
    # A site cannot bleed if it was never probed, so bleeding is kept only for
    # sites this panel actually charted.
    bleeding <- union(
      if (is.null(previous$bop)) character() else as.character(unlist(previous$bop)),
      sites[sites %in% parsed$bop]
    )
    if (length(bleeding)) {
      perio$bop <- as.list(bleeding)
    }
    record$perio <- perio
  }

  if (length(parsed$furcation)) {
    previous <- if (is.list(record$furcation)) record$furcation else list()
    record$furcation <- utils::modifyList(previous, parsed$furcation)
  }

  if (length(parsed$plaque)) {
    previous <- if (is.null(record$plaque)) character() else as.character(unlist(record$plaque))
    surfaces <- union(previous, parsed$plaque)
    record$plaque <- as.list(.perio_index_surfaces[.perio_index_surfaces %in% surfaces])
  }

  # Field order matters as much as the values: a tooth record is compared to the
  # engine's own importer output key for key, and this is that order --
  # `furcation`, then the O'Leary plaque record, then the four graded indices.
  for (field in c("pi", "gi", "mpi", "mbi")) {
    if (!length(parsed[[field]])) {
      next
    }
    previous <- if (is.list(record[[field]])) record[[field]] else list()
    record[[field]] <- utils::modifyList(previous, parsed[[field]])
  }

  if (!is.na(parsed$kg)) {
    record$kg <- as.integer(parsed$kg)
  }

  record
}

#' The engine-local qualifier on a component's R4 backport bodySite extension
#'
#' @param component A parsed Observation component.
#' @param prefix The qualifier prefix (`"perio-site:"` and friends).
#' @return The part after the prefix, or `NA_character_`.
#' @noRd
component_qualifier <- function(component, prefix) {
  for (extension in component$extension) {
    if (!identical(json_scalar_chr(extension$url), .component_bodysite_url)) {
      next
    }
    code <- coding_code(extension$valueCodeableConcept, spec_json("axes.json")$localSystem)
    if (!is.na(code) && startsWith(code, prefix)) {
      return(substring(code, nchar(prefix) + 1L))
    }
  }
  NA_character_
}

#' HbA1c as NGSP percent, converting the IFCC unit when the Observation says so
#'
#' The engine exports UCUM `%`. A foreign bundle may report IFCC mmol/mol
#' instead, where a perfectly normal 42 read as a percentage is a catastrophic
#' misreading -- it would push a healthy patient to grade C. The conversion is
#' the NGSP master equation. An UNLABELLED value is taken as percent, which is
#' the common case, but only inside the range a percentage can occupy: an
#' unlabelled 42 is not one, and reading it as such would invent a diabetic.
#'
#' @param quantity A parsed Quantity.
#' @return The value in NGSP percent, or `NA_real_`.
#' @noRd
hba1c_percent <- function(quantity) {
  value <- json_scalar_num(quantity$value)
  if (is.na(value)) {
    return(NA_real_)
  }
  unit <- json_scalar_chr(quantity$code)
  if (is.na(unit)) {
    unit <- json_scalar_chr(quantity$unit)
  }
  unit <- if (is.na(unit)) "" else tolower(trimws(unit))
  if (identical(unit, "mmol/mol")) {
    return(round(0.09148 * value + 2.152, 1L))
  }
  if (unit %in% c("%", "percent")) {
    return(value)
  }
  if (nzchar(unit)) {
    # A unit we cannot interpret. Guessing is how a reading becomes a diagnosis.
    return(NA_real_)
  }
  if (value >= 3 && value <= 20) value else NA_real_
}

#' A JSON scalar as one character / number / logical, or NA
#'
#' `jsonlite::fromJSON(simplifyVector = FALSE)` makes every JSON scalar a
#' length-one list, and a bundle from elsewhere may put anything anywhere, so a
#' field that should be a scalar may arrive as a list, a vector or nothing.
#' @noRd
json_scalar_chr <- function(x) {
  x <- unlist(x, use.names = FALSE)
  if (length(x) != 1L) NA_character_ else as.character(x)
}

#' @rdname json_scalar_chr
#' @noRd
json_scalar_num <- function(x) {
  x <- unlist(x, use.names = FALSE)
  if (length(x) != 1L || !is.numeric(x)) NA_real_ else as.numeric(x)
}

#' @rdname json_scalar_chr
#' @noRd
json_scalar_lgl <- function(x) {
  x <- unlist(x, use.names = FALSE)
  if (length(x) != 1L || !is.logical(x)) NA else x
}

# The locally-coded, chart-wide Observations that belong to the case block
# rather than to `globals`. The registry pass sees them before this one does,
# and without this list it would report `diabetes-status` as a finding code it
# does not know -- which is exactly backwards.
.perio_case_evidence_codes <- c("diabetes-status")
