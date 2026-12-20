# Exporting to the OMOP Common Data Model.
#
# SOURCED. Every column name and every required flag below is read verbatim
# from the OHDSI project's own machine-readable field list,
# `inst/csv/OMOP_CDMv5.4_Field_Level.csv` in OHDSI/CommonDataModel, rather than
# from the rendered specification page, which truncates. The MEASUREMENT table
# has 23 fields and PERSON 18, in the order written out below.
#
# WHAT THE CDM CANNOT HOLD, and this is the finding rather than a complaint.
# MEASUREMENT has no anatomic-site column. A probing depth is a measurement OF
# a site OF a tooth, and version 5.4 has nowhere to put either. The convention
# ETL work falls back on is to fold the detail into `measurement_source_value`,
# a varchar(50), and that is what happens here -- as "<LOINC>|<tooth>|<site>",
# documented as a composite rather than passed off as a code. The tooth and the
# site also come back in a separate frame that is explicitly NOT part of the
# CDM, so nothing is lost to a field that cannot carry it.
#
# WHAT NEEDS A VOCABULARY THIS PACKAGE DOES NOT SHIP. Every `*_concept_id` is
# 0. Mapping LOINC to standard OMOP concepts requires the OHDSI vocabulary from
# Athena, which is a licensed download and is not vendored here. Zero is the
# CDM's own value for "no matching concept", so the tables load; they are an
# ETL's input, not its output, and the help page says so rather than implying
# that an analysis could run on them unmapped.
#
# WHAT IS NEVER WRITTEN. `case$patientName` and `case$patientDob` exist in the
# chart document. The name is not written anywhere by this function, and the
# date of birth is reduced to a year because that is the only part PERSON asks
# for. An export format is the easiest place in a package to leak an identity,
# so the omission is deliberate and tested.

# MEASUREMENT, 23 fields, OMOP CDM v5.4, in the field list's own order.
.omop_measurement_fields <- c(
  "measurement_id", "person_id", "measurement_concept_id", "measurement_date",
  "measurement_datetime", "measurement_time", "measurement_type_concept_id",
  "operator_concept_id", "value_as_number", "value_as_concept_id",
  "unit_concept_id", "range_low", "range_high", "provider_id",
  "visit_occurrence_id", "visit_detail_id", "measurement_source_value",
  "measurement_source_concept_id", "unit_source_value",
  "unit_source_concept_id", "value_source_value", "measurement_event_id",
  "meas_event_field_concept_id"
)

# PERSON, 18 fields, OMOP CDM v5.4, in the field list's own order.
.omop_person_fields <- c(
  "person_id", "gender_concept_id", "year_of_birth", "month_of_birth",
  "day_of_birth", "birth_datetime", "race_concept_id", "ethnicity_concept_id",
  "location_id", "provider_id", "care_site_id", "person_source_value",
  "gender_source_value", "gender_source_concept_id", "race_source_value",
  "race_source_concept_id", "ethnicity_source_value",
  "ethnicity_source_concept_id"
)

#' An empty frame with a CDM table's columns, in the CDM's order
#' @noRd
omop_frame <- function(fields, rows = 0L) {
  frame <- as.data.frame(
    stats::setNames(replicate(length(fields), rep(NA, rows), simplify = FALSE),
                    fields),
    stringsAsFactors = FALSE
  )
  frame
}

#' The millimetre measurements of one chart, long
#' @noRd
omop_chart_measurements <- function(chart) {
  sites <- perio_sites_table(chart, third_molars = TRUE)
  if (nrow(sites) == 0L) {
    return(NULL)
  }
  rows <- list()
  add <- function(tooth, site, code, value, source_text) {
    rows[[length(rows) + 1L]] <<- data.frame(
      tooth = tooth, site = site, loinc = code, value = value,
      value_source_value = source_text, stringsAsFactors = FALSE
    )
  }
  for (i in seq_len(nrow(sites))) {
    row <- sites[i, ]
    add(row$tooth, row$site, unname(.loinc$pd["code"]), row$pd, NA_character_)
    if (row$gm > 0) {
      add(row$tooth, row$site, unname(.loinc$recession["code"]), row$gm,
          NA_character_)
    }
    add(row$tooth, row$site, unname(.loinc$cal["code"]), row$cal, NA_character_)
    # Bleeding is categorical and its value concept needs the vocabulary. The
    # reading itself is not lost: it goes in `value_source_value`, which is
    # where the CDM puts a result it could not map.
    add(row$tooth, row$site, "perio-bop", NA_real_,
        if (isTRUE(row$bop)) "true" else "false")
  }
  do.call(rbind, rows)
}

#' Write a cohort of charts as OMOP CDM tables
#'
#' Produces the `PERSON` and `MEASUREMENT` tables of the OMOP Common Data Model
#' v5.4 from a list of charts, so that charted periodontal measurements can be
#' loaded into the model cohort studies and federated research networks are
#' built on.
#'
#' @section This is an ETL's input, not its output:
#' Every `*_concept_id` is 0, the CDM's own value for "no matching concept".
#' Mapping the LOINC codes to standard OMOP concepts needs the OHDSI vocabulary
#' from Athena, which is a licensed download this package does not ship and
#' will not approximate. The tables are shaped and populated so that an ETL can
#' map them; no analysis should be run on them before that mapping happens.
#' `unmapped` lists exactly which source codes need it.
#'
#' @section The CDM has nowhere to put a tooth:
#' `MEASUREMENT` in v5.4 carries no anatomic-site column, and a probing depth
#' is a measurement of one site of one tooth. The detail is folded into
#' `measurement_source_value` as `"<LOINC>|<tooth>|<site>"`, which is the
#' convention ETL work uses and is a composite string rather than a code. The
#' same three parts come back separately in `sites`, which is deliberately NOT
#' a CDM table, so the information survives a field that cannot hold it.
#'
#' @section The date is not guessed:
#' `measurement_date` is required by the CDM. It is taken from the chart's
#' `case$examDate` when the chart carries one, and otherwise from
#' `measurement_date`. If a chart has neither, this is an error. Defaulting to
#' today's date would put every historical examination on the day of the export
#' and silently corrupt every temporal analysis downstream, which is the one
#' failure this function will not produce quietly.
#'
#' @section What it will not write:
#' The chart document can carry `case$patientName` and `case$patientDob`. The
#' name is never written. The date of birth is reduced to `year_of_birth`,
#' which is the only part `PERSON` asks for, and the day and month are left
#' empty even though the CDM has columns for them. An export is the easiest
#' place in a package to leak an identity, so this is deliberate and tested.
#'
#' `PERSON` is otherwise a stub: the chart holds no sex, race or ethnicity, and
#' the CDM requires all three. They are written as concept 0.
#'
#' @param charts A named list of [odontogram_chart()] objects, one per person.
#'   The names become `person_source_value`.
#' @param dir A directory to write `person.csv` and `measurement.csv` into.
#'   `NULL` returns the tables without writing anything.
#' @param measurement_date A fallback examination date, `YYYY-MM-DD`, for
#'   charts whose `case$examDate` is absent.
#'
#' @return A list of `person`, `measurement` (both with the CDM's columns in
#'   the CDM's order), `sites` (tooth and site per `measurement_id`, not a CDM
#'   table) and `unmapped` (the source codes needing the OHDSI vocabulary).
#' @references OHDSI. OMOP Common Data Model v5.4, field-level specification.
#'   <https://ohdsi.github.io/CommonDataModel/cdm54.html>
#' @seealso [write_fhir()] for clinical interchange, which carries the tooth
#'   and the site properly, and [read_nhanes()] for a cohort to export.
#' @export
#' @examples
#' charts <- list(`1001` = read_odontogram(system.file(
#'   "extdata", "periodontal-record.json", package = "odontogram"
#' )))
#' omop <- write_omop(charts, measurement_date = "2024-05-01")
#' names(omop$measurement)
#' head(omop$measurement[, c("person_id", "measurement_source_value",
#'                           "value_as_number")], 4)
#' omop$unmapped
write_omop <- function(charts, dir = NULL, measurement_date = NULL) {
  if (!is.list(charts) || length(charts) == 0L ||
      !all(vapply(charts, is_odontogram_chart, logical(1)))) {
    stop("`charts` must be a non-empty list of `odontogram_chart` objects.",
         call. = FALSE)
  }
  if (is.null(names(charts)) || any(!nzchar(names(charts)))) {
    stop(
      "`charts` must be named: the names become `person_source_value`, which ",
      "is the only link back from the exported tables to the source records.",
      call. = FALSE
    )
  }
  if (!is.null(measurement_date) &&
      !grepl("^\\d{4}-\\d{2}-\\d{2}$", measurement_date)) {
    stop("`measurement_date` must be an ISO date, YYYY-MM-DD.", call. = FALSE)
  }

  keys <- names(charts)
  person <- omop_frame(.omop_person_fields, length(keys))
  person$person_id <- seq_along(keys)
  person$person_source_value <- keys
  person$gender_concept_id <- 0L
  person$race_concept_id <- 0L
  person$ethnicity_concept_id <- 0L
  person$year_of_birth <- vapply(charts, function(chart) {
    dob <- json_scalar_chr(chart$case[["patientDob"]])
    if (is.na(dob)) NA_integer_ else as.integer(substr(dob, 1L, 4L))
  }, integer(1), USE.NAMES = FALSE)

  blocks <- list()
  for (i in seq_along(keys)) {
    chart <- charts[[i]]
    exam <- json_scalar_chr(chart$case[["examDate"]])
    date <- if (!is.na(exam)) exam else measurement_date
    if (is.null(date)) {
      stop(
        "Chart `", keys[i], "` carries no `case$examDate` and no ",
        "`measurement_date` was given. `measurement_date` is required by the ",
        "CDM and is not defaulted to today: that would date every historical ",
        "examination to the day of the export.",
        call. = FALSE
      )
    }
    readings <- omop_chart_measurements(chart)
    if (is.null(readings)) next
    readings$person_id <- i
    readings$measurement_date <- date
    blocks[[length(blocks) + 1L]] <- readings
  }

  if (length(blocks) == 0L) {
    measurement <- omop_frame(.omop_measurement_fields, 0L)
    sites <- data.frame(measurement_id = integer(0), tooth = character(0),
                        site = character(0), stringsAsFactors = FALSE)
    unmapped <- data.frame(source_value = character(0), rows = integer(0),
                           stringsAsFactors = FALSE)
    out <- list(person = person, measurement = measurement, sites = sites,
                unmapped = unmapped)
    return(omop_maybe_write(out, dir))
  }

  readings <- do.call(rbind, blocks)
  measurement <- omop_frame(.omop_measurement_fields, nrow(readings))
  measurement$measurement_id <- seq_len(nrow(readings))
  measurement$person_id <- readings$person_id
  measurement$measurement_concept_id <- 0L
  measurement$measurement_date <- readings$measurement_date
  measurement$measurement_type_concept_id <- 0L
  measurement$value_as_number <- readings$value
  measurement$value_as_concept_id <- ifelse(
    is.na(readings$value_source_value), NA_integer_, 0L
  )
  measurement$unit_concept_id <- ifelse(is.na(readings$value), NA_integer_, 0L)
  measurement$unit_source_value <- ifelse(
    is.na(readings$value), NA_character_, "mm"
  )
  measurement$measurement_source_value <- paste(
    readings$loinc, readings$tooth, readings$site, sep = "|"
  )
  measurement$measurement_source_concept_id <- 0L
  measurement$value_source_value <- readings$value_source_value

  sites <- data.frame(
    measurement_id = measurement$measurement_id,
    tooth = readings$tooth,
    site = readings$site,
    source_code = readings$loinc,
    stringsAsFactors = FALSE
  )
  counts <- table(readings$loinc)
  unmapped <- data.frame(
    source_value = names(counts),
    rows = as.integer(counts),
    needs = "OHDSI vocabulary (Athena) to map to a standard concept",
    stringsAsFactors = FALSE
  )

  omop_maybe_write(
    list(person = person, measurement = measurement, sites = sites,
         unmapped = unmapped),
    dir
  )
}

#' Write the CDM tables to a directory, or return them unwritten
#' @noRd
omop_maybe_write <- function(tables, dir) {
  if (is.null(dir)) {
    return(tables)
  }
  if (!dir.exists(dir)) {
    dir.create(dir, recursive = TRUE)
  }
  for (name in c("person", "measurement")) {
    utils::write.csv(
      tables[[name]], file.path(dir, paste0(name, ".csv")),
      row.names = FALSE, na = ""
    )
  }
  invisible(tables)
}
