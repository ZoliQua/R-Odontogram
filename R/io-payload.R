# Reading and writing the engine's own chart document.

#' Read a chart document
#'
#' Reads a chart exported by the React Advanced Odontogram engine -- the JSON
#' its `exportStatus()` writes and its `importStatus()` reads -- and returns it
#' as an [odontogram_chart()].
#'
#' @section Versions:
#' Every payload version from 1.4 up is a chart document, and the version string
#' is not something to compare for equality: the engine itself makes only one
#' comparison, "older than 2.3". A document older than 2.0 is a different
#' contract -- its fields were renamed on the way to 2.x and the published
#' schema deliberately rejects it -- so it is refused here with that said
#' plainly, rather than read into a shape it does not have.
#'
#' @param x A path to a JSON file, or the JSON text itself. A string is treated
#'   as a path when a file of that name exists, and as JSON when it begins with
#'   an opening brace; anything else is an error that says so, rather than a
#'   parse failure from deep inside the JSON reader.
#' @param validate What to do when the document disagrees with the published
#'   payload schema: `"warn"` (the default), `"error"` or `"none"`. See
#'   [odontogram_chart()].
#'
#' @return An [odontogram_chart()].
#'
#' @examples
#' json <- '{"version":"2.22","globals":{},"teeth":{"16":{"mobility":"m1"}}}'
#' read_odontogram(json)
#'
#' @seealso [write_odontogram()] to write one back, [validate_payload()] for
#'   the schema check on its own.
#' @export
read_odontogram <- function(x, validate = c("warn", "error", "none")) {
  validate <- match.arg(validate)
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    stop("`x` must be a single path or a single JSON string.", call. = FALSE)
  }

  if (file.exists(x)) {
    source <- x
    text <- readLines(x, warn = FALSE, encoding = "UTF-8")
  } else if (startsWith(trimws(x), "{")) {
    source <- "<json>"
    text <- x
  } else {
    stop(
      sprintf(
        "`%s` is neither a readable file nor JSON text (JSON text begins with `{`).",
        if (nchar(x) > 60L) paste0(substr(x, 1L, 57L), "...") else x
      ),
      call. = FALSE
    )
  }

  # `simplifyVector = FALSE` is required, not a preference: simplification
  # turns a one-element array into a scalar and a longer one into a vector,
  # which loses exactly the JSON types the schema constrains.
  document <- jsonlite::fromJSON(
    paste(text, collapse = "\n"),
    simplifyVector = FALSE
  )
  if (!is.list(document) || is.null(names(document))) {
    stop(
      sprintf("%s is valid JSON but not a chart document (it is not an object).", source),
      call. = FALSE
    )
  }

  version <- document$version
  if (!is.null(version) && is_pre_2x_payload(version)) {
    stop(
      sprintf(
        paste0(
          "%s is a payload %s document. Payload 1.x is a different contract -- its ",
          "fields were renamed on the way to 2.x -- and this package does not migrate it. ",
          "Open it in the engine once and export it again; the engine's importer still ",
          "reads 1.4 and up, and writes %s."
        ),
        source, version, spec_info()$contract$payloadVersion
      ),
      call. = FALSE
    )
  }

  odontogram_chart(document, validate = validate, source = source)
}

#' Is a payload version older than the 2.x contract?
#'
#' @param version A payload version string.
#' @return `TRUE` when the version is 1.x or older.
#' @noRd
is_pre_2x_payload <- function(version) {
  version <- as.character(version)[[1L]]
  major <- suppressWarnings(as.integer(sub("\\..*$", "", version)))
  !is.na(major) && major < 2L
}

#' Write a chart document
#'
#' Writes an [odontogram_chart()] back out as the engine's chart JSON.
#'
#' What was read is what is written: the document is kept as it arrived, so a
#' chart read and written again differs from its source only in the tooth keys
#' the specification requires a reader to ignore (see [chart_dropped()]) and in
#' formatting. Nothing is renamed, defaulted or filled in -- an absent axis
#' means *not charted*, and writing a value for it would be inventing a clinical
#' finding.
#'
#' @param chart An `odontogram_chart`.
#' @param path Where to write. `NULL` returns the JSON as a string instead.
#' @param pretty Whether to indent the output.
#'
#' @return Invisibly the path, or the JSON text when `path` is `NULL`.
#'
#' @examples
#' chart <- read_odontogram('{"version":"2.22","globals":{},"teeth":{"16":{"mobility":"m1"}}}')
#' cat(write_odontogram(chart, pretty = TRUE))
#'
#' @seealso [read_odontogram()].
#' @export
write_odontogram <- function(chart, path = NULL, pretty = FALSE) {
  stop_if_not_chart(chart)
  document <- list(
    version = chart$version,
    globals = chart$globals,
    teeth = chart$teeth
  )
  if (!is.null(chart$case)) {
    document$case <- chart$case
  }
  if (!is.null(chart$plan)) {
    document$plan <- chart$plan
  }
  # `auto_unbox` is what keeps a scalar a scalar; without it every string would
  # be written as a one-element array and the document would no longer validate.
  # `schema_shape_json()` does the same job for the other end of the ambiguity:
  # an empty container, which R cannot spell distinctly and `jsonlite` writes as
  # `[]` unless told which positions the schema calls objects.
  json <- jsonlite::toJSON(
    schema_shape_json(document, spec_json("payload.schema.json")),
    auto_unbox = TRUE,
    pretty = pretty,
    null = "null",
    na = "null"
  )
  if (is.null(path)) {
    return(as.character(json))
  }
  writeLines(as.character(json), path, useBytes = TRUE)
  invisible(path)
}
