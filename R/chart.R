# The chart object: one patient's charted state, as this package carries it.

#' The 32 permanent teeth, in chart order
#'
#' FDI two-digit tooth numbers in the order a chart is read: upper right to
#' upper left, then lower left to lower right. This is the order the engine
#' iterates, and the order a chart's teeth are stored in, so a table, a plot
#' axis and the chart on screen agree.
#'
#' Only permanent teeth are numbered. A primary tooth is charted in its
#' permanent successor's slot with `toothSelection = "milktooth"` rather than
#' under an FDI primary number, so numbers 51-85 never appear in a chart
#' document.
#'
#' @return A character vector of 32 FDI tooth numbers.
#'
#' @examples
#' fdi_teeth()
#'
#' @export
fdi_teeth <- function() {
  c(
    paste0("1", 8:1), paste0("2", 1:8),
    paste0("3", 8:1), paste0("4", 1:8)
  )
}

#' A charted odontogram
#'
#' Wraps a parsed chart document as an `odontogram_chart`: the object every
#' other function in this package reads. The document is kept as it was
#' written, so nothing in it is lost; what the constructor adds is a canonical
#' tooth order, the record of what was dropped, and the result of checking it
#' against the published schema.
#'
#' @section What it does to the document:
#' Tooth keys outside the FDI permanent range are removed, and recorded in the
#' chart's `dropped` attribute. The specification requires this: the engine's
#' importer iterates the 32 FDI numbers and ignores anything else, so a
#' conformant reader must ignore a non-FDI key rather than reject the document.
#' Nothing else is added, removed, renamed or coerced.
#'
#' @param x A parsed chart document: a named list with `version`, `globals` and
#'   `teeth`, as `jsonlite::fromJSON(simplifyVector = FALSE)` produces.
#' @param validate What to do when the document disagrees with the published
#'   payload schema. `"warn"` (the default) reads it and warns; `"error"`
#'   refuses it; `"none"` skips the check. Remember that the schema is a
#'   producer contract and the engine's own importer is more tolerant, so
#'   `"error"` is right for "the engine must have written this" and wrong for
#'   "some tool wrote this and I want to read it anyway".
#' @param source What the document was read from, for printing. Defaults to a
#'   description of `x`'s origin.
#'
#' @return An `odontogram_chart`: a list with the elements `version`,
#'   `globals`, `teeth`, `case` and `plan`, carrying the attributes `problems`
#'   (the schema disagreements), `dropped` (the non-FDI tooth keys that were
#'   removed), `source` and `spec` (the specification release it was checked
#'   against).
#'
#' @examples
#' chart <- odontogram_chart(list(
#'   version = "2.22",
#'   globals = list(),
#'   teeth = list(`16` = list(mobility = "m1", caries = list("caries-occlusal")))
#' ))
#' chart
#' chart_problems(chart)
#'
#' @seealso [read_odontogram()] to read one from a file, [validate_payload()]
#'   for the schema check on its own.
#' @export
odontogram_chart <- function(x,
                             validate = c("warn", "error", "none"),
                             source = NULL) {
  validate <- match.arg(validate)
  if (!is.list(x) || is.null(names(x))) {
    stop(
      "`x` must be a parsed chart document: a named list with `version`, ",
      "`globals` and `teeth`.",
      call. = FALSE
    )
  }
  if (is.null(source)) {
    source <- paste0("<", class(x)[[1L]], ">")
  }

  problems <- if (identical(validate, "none")) character() else validate_payload(x)
  if (length(problems) && identical(validate, "error")) {
    stop(chart_problem_message(problems, source, "does not match"), call. = FALSE)
  }

  teeth <- select_fdi_teeth(x$teeth)
  plan <- if (is.null(x$plan)) NULL else select_fdi_teeth(x$plan)
  dropped <- unique(c(attr(teeth, "dropped"), attr(plan, "dropped")))

  if (length(problems) && identical(validate, "warn")) {
    warning(chart_problem_message(problems, source, "does not match"), call. = FALSE)
  }

  structure(
    list(
      version = if (is.null(x$version)) NA_character_ else as.character(x$version)[[1L]],
      globals = if (is.null(x$globals)) list() else x$globals,
      teeth = unclass_dropped(teeth),
      case = x$case,
      plan = unclass_dropped(plan)
    ),
    problems = problems,
    dropped = dropped,
    source = source,
    spec = list(
      engine = spec_info()$engine$version,
      payloadVersion = spec_info()$contract$payloadVersion
    ),
    class = "odontogram_chart"
  )
}

#' A tooth map in the engine's own key order
#'
#' Ascending numeric tooth number. Not an arch order and not a choice: the
#' engine's charts are JavaScript objects keyed by tooth number, and an
#' integer-like object key is iterated in ascending numeric order whatever order
#' it was inserted in. So every document the engine writes, and every payload its
#' FHIR importer rebuilds, is in this order -- the published goldens record it --
#' and it is the order its exporter emits per-tooth resources in.
#'
#' R preserves insertion order instead, so the order has to be applied here. It
#' is applied once, on the way in, so that a chart always holds its teeth the way
#' the reference implementation would: both writers then reproduce the engine's
#' output without each having to remember to sort, and a document read and
#' written back comes out byte-for-byte the same.
#'
#' Anatomical order is a separate, presentational thing: `tooth` in
#' [odontogram_table()] is a factor whose levels are [fdi_teeth()], so ordering a
#' frame by it sorts along the arch.
#'
#' @param teeth A tooth map, or `NULL`.
#' @return The same map, reordered. Keys that are not numeric sort last, by
#'   name, so a malformed key cannot silently take a position among real teeth.
#' @noRd
engine_tooth_order <- function(teeth) {
  keys <- names(teeth)
  if (is.null(keys) || length(keys) == 0L) {
    return(teeth)
  }
  numeric_key <- suppressWarnings(as.numeric(keys))
  teeth[order(is.na(numeric_key), numeric_key, keys)]
}

#' Keep only the FDI permanent tooth keys, remembering what was dropped
#'
#' @param teeth A tooth map from a chart document, or `NULL`.
#' @return The map in the engine's own tooth order, with a `dropped` attribute naming
#'   the keys that were removed.
#' @noRd
select_fdi_teeth <- function(teeth) {
  if (is.null(teeth) || length(teeth) == 0L) {
    return(structure(list(), dropped = character()))
  }
  keys <- names(teeth)
  if (is.null(keys)) {
    # A tooth map that is not keyed is already a schema problem, reported as
    # such; there is nothing here to salvage.
    return(structure(list(), dropped = character()))
  }
  known <- keys[keys %in% fdi_teeth()]
  structure(engine_tooth_order(teeth[known]), dropped = setdiff(keys, known))
}

#' Strip the bookkeeping attribute from a selected tooth map
#'
#' @param teeth The result of `select_fdi_teeth()`, or `NULL`.
#' @return The same map with no `dropped` attribute.
#' @noRd
unclass_dropped <- function(teeth) {
  if (is.null(teeth)) {
    return(NULL)
  }
  attr(teeth, "dropped") <- NULL
  teeth
}

#' One message describing a document's schema disagreements
#'
#' @param problems The problems, as [validate_payload()] returns them.
#' @param source What the document came from.
#' @param verb How to phrase the disagreement.
#' @return A length-one character vector.
#' @noRd
chart_problem_message <- function(problems, source, verb) {
  shown <- utils::head(problems, 10L)
  sprintf(
    "%s %s the published payload schema (engine %s, payload %s) in %d %s:\n- %s%s",
    source, verb, spec_info()$engine$version, spec_info()$contract$payloadVersion,
    length(problems), if (length(problems) == 1L) "way" else "ways",
    paste(shown, collapse = "\n- "),
    if (length(problems) > length(shown)) {
      sprintf("\n- ... and %d more; see `chart_problems()`.", length(problems) - length(shown))
    } else {
      ""
    }
  )
}

#' Is this an odontogram chart?
#'
#' @param x Any object.
#' @return `TRUE` for an `odontogram_chart`.
#'
#' @examples
#' is_odontogram_chart(odontogram_chart(list(version = "2.22", teeth = list())))
#' is_odontogram_chart(list())
#'
#' @export
is_odontogram_chart <- function(x) {
  inherits(x, "odontogram_chart")
}

#' How a chart disagreed with the published schema
#'
#' The schema problems found when the chart was built, kept on the object so
#' that a warning scrolling past is not the only record of them.
#'
#' @param chart An `odontogram_chart`.
#' @return A character vector of problems, empty when the chart matched the
#'   schema. Also empty when it was built with `validate = "none"`, which is not
#'   the same thing -- [chart_source()] reports which.
#'
#' @examples
#' chart <- suppressWarnings(odontogram_chart(list(
#'   version = "2.22", globals = list(), teeth = list(`16` = list(mobility = "m9"))
#' )))
#' chart_problems(chart)
#'
#' @export
chart_problems <- function(chart) {
  stop_if_not_chart(chart)
  attr(chart, "problems")
}

#' Tooth keys a chart carried that are not FDI numbers
#'
#' @param chart An `odontogram_chart`.
#' @return A character vector of the keys removed when the chart was built,
#'   empty when there were none.
#'
#' @details
#' The specification requires a reader to ignore these rather than reject the
#' document, so they are removed -- but removing data without saying so is how
#' a defect in a producer stays invisible, which is why they are kept here.
#'
#' @examples
#' chart <- odontogram_chart(list(
#'   version = "2.22", globals = list(),
#'   teeth = list(`16` = list(), `50` = list())
#' ))
#' chart_dropped(chart)
#'
#' @export
chart_dropped <- function(chart) {
  stop_if_not_chart(chart)
  attr(chart, "dropped")
}

#' Where a chart was read from
#'
#' @param chart An `odontogram_chart`.
#' @return The source description the chart was built with.
#'
#' @examples
#' chart_source(odontogram_chart(list(version = "2.22", teeth = list())))
#'
#' @export
chart_source <- function(chart) {
  stop_if_not_chart(chart)
  attr(chart, "source")
}

#' Refuse anything that is not a chart
#'
#' @param chart The object to check.
#' @return Invisibly `TRUE`, or an error.
#' @noRd
stop_if_not_chart <- function(chart) {
  if (!is_odontogram_chart(chart)) {
    stop(
      "expected an `odontogram_chart`, got a ", class(chart)[[1L]],
      ". See `read_odontogram()` and `odontogram_chart()`.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Refuse a flag that is not one
#'
#' `if (flag)` accepts a string and a number and errors only on `NA`, so a
#' mistyped argument changes an index's definition silently rather than loudly.
#'
#' @param flag The value to check.
#' @param name The argument's name, for the message.
#' @return Invisibly `TRUE`, or an error.
#' @noRd
stop_if_not_flag <- function(flag, name) {
  if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) {
    stop("`", name, "` must be TRUE or FALSE.", call. = FALSE)
  }
  invisible(TRUE)
}

#' @export
print.odontogram_chart <- function(x, ...) {
  charted <- lengths(x$teeth) > 0L
  cat(sprintf(
    "<odontogram_chart> payload %s, %d of 32 teeth charted\n",
    x$version, sum(charted)
  ))
  cat(sprintf("  source:  %s\n", attr(x, "source")))
  if (sum(charted)) {
    cat(sprintf("  teeth:   %s\n", paste(names(x$teeth)[charted], collapse = " ")))
  }
  cat(sprintf(
    "  plan:    %s\n",
    if (is.null(x$plan)) "none" else sprintf("%d teeth", length(x$plan))
  ))
  cat(sprintf("  case:    %s\n", if (is.null(x$case)) "none" else "present"))
  dropped <- attr(x, "dropped")
  if (length(dropped)) {
    cat(sprintf(
      "  dropped: %s (not FDI tooth numbers)\n",
      paste(dropped, collapse = ", ")
    ))
  }
  problems <- attr(x, "problems")
  if (length(problems)) {
    cat(sprintf(
      "  schema:  %d disagreement%s with payload %s; see `chart_problems()`\n",
      length(problems), if (length(problems) == 1L) "" else "s",
      attr(x, "spec")$payloadVersion
    ))
  }
  invisible(x)
}
