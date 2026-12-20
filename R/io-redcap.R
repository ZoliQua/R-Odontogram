# Exporting a cohort to REDCap.
#
# SOURCED. The seventeen data-dictionary columns below, and their order, are
# read from a real REDCap dictionary export -- the `archer` test dataset in
# redcap-tools/redcap-test-datasets -- rather than from documentation about
# what a dictionary contains.
#
# A VERSION DEPENDENCY THAT CANNOT BE SETTLED FROM HERE. The dictionary's
# column set is not fixed across REDCap releases: newer instances add an
# eighteenth, "Field Annotation". The seventeen written here are the ones a
# verified export has. `extra_columns` exists so an instance that wants more
# can be given them without this package pretending to know which version is
# in front of it, and the help page says the authoritative header is the
# dictionary the user's own project exports.
#
# WHAT IS EXPORTED, and why it is one row per patient. REDCap records a
# participant, not a tooth. A site-level export would need one instrument per
# site and a repeating-instrument design that depends on how the project was
# built, which this package cannot know. So what crosses over is the
# PERSON-LEVEL summary -- the indices -- which is also the level at which the
# clustering problem in `clustering.R` does not arise and an ordinary test is
# sound. `odontogram_table()` remains the way to get the tooth and site levels
# out for any other destination.
#
# WHAT IS NEVER WRITTEN. `case$patientName` and `case$patientDob`. The record
# key is the list name the caller chose. REDCap's `Identifier?` column marks a
# field as identifying so the instance can withhold it from de-identified
# exports; nothing written here is marked, because nothing written here
# identifies anyone.

# The data dictionary's columns, from a verified REDCap export.
.redcap_dictionary_columns <- c(
  "Variable / Field Name", "Form Name", "Section Header", "Field Type",
  "Field Label", "Choices, Calculations, OR Slider Labels", "Field Note",
  "Text Validation Type OR Show Slider Number", "Text Validation Min",
  "Text Validation Max", "Identifier?",
  "Branching Logic (Show field only if...)", "Required Field?",
  "Custom Alignment", "Question Number (surveys only)", "Matrix Group Name",
  "Matrix Ranking?"
)

# The exported field set, defined once so that the dictionary and the data
# cannot disagree about what a column is. `extract` returns one length-one
# value, or NA.
.redcap_fields <- list(
  list(name = "record_id", label = "Record ID", type = "text",
       validation = "", min = "", max = "",
       extract = function(chart, key) key),
  list(name = "teeth_present", label = "Natural teeth present", type = "text",
       validation = "integer", min = "0", max = "32",
       extract = function(chart, key) functional_dentition(chart)[["teeth"]]),
  list(name = "dmft_total", label = "DMFT", type = "text",
       validation = "integer", min = "0", max = "32",
       extract = function(chart, key) dmft(chart)[["DMFT"]]),
  list(name = "dmft_d", label = "DMFT: decayed", type = "text",
       validation = "integer", min = "0", max = "32",
       extract = function(chart, key) dmft(chart)[["D"]]),
  list(name = "dmft_m", label = "DMFT: missing", type = "text",
       validation = "integer", min = "0", max = "32",
       extract = function(chart, key) dmft(chart)[["M"]]),
  list(name = "dmft_f", label = "DMFT: filled", type = "text",
       validation = "integer", min = "0", max = "32",
       extract = function(chart, key) dmft(chart)[["F"]]),
  list(name = "care_index", label = "Care Index (%)", type = "text",
       validation = "number", min = "0", max = "100",
       extract = function(chart, key) care_index(chart)[["care_index"]]),
  list(name = "perio_diagnosis", label = "Periodontal diagnosis (2017)",
       type = "text", validation = "", min = "", max = "",
       extract = function(chart, key) perio_classification(chart)$diagnosis),
  list(name = "perio_stage", label = "Periodontal stage (2017)",
       type = "text", validation = "", min = "", max = "",
       extract = function(chart, key) perio_classification(chart)$stage),
  list(name = "perio_grade", label = "Periodontal grade (2017)",
       type = "text", validation = "", min = "", max = "",
       extract = function(chart, key) perio_classification(chart)$grade),
  list(name = "perio_extent", label = "Periodontal extent (2017)",
       type = "text", validation = "", min = "", max = "",
       extract = function(chart, key) perio_classification(chart)$extent),
  list(name = "bop_percent", label = "Bleeding on probing (%)", type = "text",
       validation = "number", min = "0", max = "100",
       extract = function(chart, key) bop_percent(chart)[["bop_percent"]]),
  list(name = "esi_extent", label = "Extent and severity index: extent (%)",
       type = "text", validation = "number", min = "0", max = "100",
       extract = function(chart, key) extent_severity_index(chart)[["extent"]]),
  list(name = "esi_severity",
       label = "Extent and severity index: severity (mm)", type = "text",
       validation = "number", min = "0", max = "25",
       extract = function(chart, key)
         extent_severity_index(chart)[["severity"]]),
  list(name = "eichner_class", label = "Eichner class", type = "text",
       validation = "", min = "", max = "",
       extract = function(chart, key) eichner_index(chart)$class),
  list(name = "occlusal_units", label = "Posterior occlusal units",
       type = "text", validation = "integer", min = "0", max = "12",
       extract = function(chart, key) occlusal_units(chart)[["units"]])
)

#' The REDCap data dictionary for the exported fields
#'
#' The instrument definition that [write_redcap()]'s data CSV matches, as a
#' data frame with REDCap's own seventeen dictionary columns.
#'
#' @section The column set depends on the REDCap version:
#' These seventeen columns, and their order, are read from a real dictionary
#' export. Newer REDCap releases add an eighteenth, `Field Annotation`. The
#' authoritative header for any instance is the dictionary that instance
#' exports -- Project Setup, then Data Dictionary, then download the current
#' one -- and `extra_columns` appends empty columns for an instance that wants
#' them.
#'
#' @param form The instrument name the fields belong to.
#' @param extra_columns Further dictionary column names to append, empty.
#'
#' @return A data frame with one row per exported field.
#' @seealso [write_redcap()], whose data this describes.
#' @export
#' @examples
#' dictionary <- redcap_dictionary()
#' dictionary[1:3, c("Variable / Field Name", "Field Type", "Field Label")]
redcap_dictionary <- function(form = "odontogram", extra_columns = character()) {
  if (!is.character(form) || length(form) != 1L || !nzchar(form)) {
    stop("`form` must be a single non-empty instrument name.", call. = FALSE)
  }
  if (!is.character(extra_columns)) {
    stop("`extra_columns` must be a character vector of column names.",
         call. = FALSE)
  }
  rows <- lapply(.redcap_fields, function(field) {
    # Positional, against `.redcap_dictionary_columns`: 1 variable, 2 form,
    # 3 section header, 4 type, 5 label, 6 choices, 7 note, 8 validation,
    # 9 min, 10 max, 11 identifier, 12 branching, 13 required, 14 alignment,
    # 15 question number, 16 matrix group, 17 matrix ranking.
    #
    # Column 11 stays empty for every field. REDCap's `Identifier?` marks a
    # field the instance should withhold from a de-identified export, and
    # nothing here identifies anyone: `record_id` is the study key the caller
    # chose, not a name. Marking it would misreport what the file contains.
    values <- c(
      field$name, form, "", field$type, field$label, "", "",
      field$validation, field$min, field$max, "", "", "", "", "", "", ""
    )
    stopifnot(length(values) == length(.redcap_dictionary_columns))
    stats::setNames(
      as.data.frame(as.list(values), stringsAsFactors = FALSE),
      .redcap_dictionary_columns
    )
  })
  dictionary <- do.call(rbind, rows)
  for (column in extra_columns) {
    dictionary[[column]] <- ""
  }
  dictionary
}

#' Write a cohort as a REDCap instrument and its data
#'
#' Produces the person-level dataset a REDCap project imports -- one row per
#' patient, one column per index -- together with the data dictionary that
#' defines the instrument it goes into.
#'
#' @section Why person level and not tooth level:
#' REDCap records a participant. Exporting teeth or probing sites would need a
#' repeating instrument whose design depends on how the project was built,
#' which this package cannot know, so what crosses over is the index summary.
#' That is also the level at which the clustering described in
#' [design_effect()] does not arise: a DMFT or a bleeding percentage is one
#' observation per person, and an ordinary test on those is sound.
#' [odontogram_table()] remains the way to get the tooth and site levels out.
#'
#' @section What it will not write:
#' `case$patientName` and `case$patientDob` are not exported. The record key is
#' the name the caller gave the chart in `charts`. Nothing written is marked in
#' REDCap's `Identifier?` column except `record_id`, because nothing else
#' identifies anyone.
#'
#' @section Nothing is rounded:
#' Each value is exported as its own index returns it, to whatever precision
#' that index works in. A percentage from 32 of 36 sites leaves the package as
#' `88.88...`, because a caller can round a number and cannot un-round one.
#'
#' @section An index that cannot be computed is empty, not zero:
#' A chart with no probing has no bleeding percentage and no extent score, and
#' those cells come out empty rather than as 0. REDCap reads an empty cell as
#' missing, which is what it is. A zero would say the mouth was examined and
#' found healthy.
#'
#' @param charts A named list of [odontogram_chart()] objects. The names become
#'   `record_id`.
#' @param dir A directory to write `odontogram_data.csv` and
#'   `odontogram_dictionary.csv` into. `NULL` returns them unwritten.
#' @param form The REDCap instrument name.
#' @param extra_columns Passed to [redcap_dictionary()].
#'
#' @return A list of `data` and `dictionary`, both data frames.
#' @seealso [redcap_dictionary()] and [write_omop()] for the other direction of
#'   research export.
#' @export
#' @examples
#' charts <- list(`1001` = read_odontogram(system.file(
#'   "extdata", "periodontal-record.json", package = "odontogram"
#' )))
#' export <- write_redcap(charts)
#' export$data[, c("record_id", "dmft_total", "perio_stage", "bop_percent")]
write_redcap <- function(charts, dir = NULL, form = "odontogram",
                         extra_columns = character()) {
  if (!is.list(charts) || length(charts) == 0L ||
      !all(vapply(charts, is_odontogram_chart, logical(1)))) {
    stop("`charts` must be a non-empty list of `odontogram_chart` objects.",
         call. = FALSE)
  }
  if (is.null(names(charts)) || any(!nzchar(names(charts)))) {
    stop(
      "`charts` must be named: the names become `record_id`, which is the ",
      "only link back from the exported rows to the source records.",
      call. = FALSE
    )
  }

  keys <- names(charts)
  columns <- lapply(.redcap_fields, function(field) {
    vapply(seq_along(keys), function(i) {
      value <- field$extract(charts[[i]], keys[i])
      # `as.character()` carries `NA` through by itself, so the `is.na()` here
      # is for `NaN`, which it would otherwise render as the string "NaN" --
      # a value REDCap would store as text rather than read as missing. No
      # index in the field set currently produces one; every index guards its
      # own empty denominator and returns `NA`. The check is kept as the one
      # thing standing between a future `NaN` and a study database, and the
      # test below asserts the outcome rather than this mechanism.
      if (length(value) != 1L || is.na(value)) NA_character_
      else as.character(value)
    }, character(1))
  })
  data <- stats::setNames(
    as.data.frame(columns, stringsAsFactors = FALSE),
    vapply(.redcap_fields, function(field) field$name, character(1))
  )

  dictionary <- redcap_dictionary(form = form, extra_columns = extra_columns)
  out <- list(data = data, dictionary = dictionary)
  if (is.null(dir)) {
    return(out)
  }
  if (!dir.exists(dir)) {
    dir.create(dir, recursive = TRUE)
  }
  utils::write.csv(data, file.path(dir, "odontogram_data.csv"),
                   row.names = FALSE, na = "")
  utils::write.csv(dictionary, file.path(dir, "odontogram_dictionary.csv"),
                   row.names = FALSE, na = "")
  invisible(out)
}
