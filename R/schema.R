# A JSON Schema validator for exactly the schema this package vendors.
#
# The vendored `payload.schema.json` is draft 2020-12, but it uses a small,
# closed set of keywords: type, enum, pattern, minimum, maximum, multipleOf,
# minLength, uniqueItems, properties, additionalProperties, propertyNames,
# items, required and `$ref` into `$defs`. Validating that subset is about two
# hundred lines of R.
#
# The alternative was `jsonvalidate`, which imports V8 -- a system dependency
# this package exists partly to avoid, and one that would make the whole thing
# unbuildable where no JavaScript engine is available. The cost of writing it
# here is that a future spec release could use a keyword this validator does
# not implement, and a validator that silently ignores a constraint reports a
# document as valid when it is not. `schema_keywords()` and the test built on
# it close exactly that hole: the subset is declared, and the vendored schema is
# asserted to stay inside it. Re-vendoring a release that steps outside fails a
# test by keyword name.
#
# The schema itself is not untrusted input: it is installed package data whose
# bytes `verify_spec()` checks against the engine's published digest.

# Keywords this validator enforces. A keyword in the vendored schema that is
# not here or in `.schema_annotations` is unimplemented, and the schema would
# be validated more loosely than it reads.
.schema_assertions <- c(
  "type", "enum", "const", "pattern", "minLength", "maxLength",
  "minimum", "maximum", "exclusiveMinimum", "exclusiveMaximum", "multipleOf",
  "minItems", "maxItems", "uniqueItems", "items",
  "properties", "additionalProperties", "propertyNames", "required",
  "minProperties", "maxProperties", "$ref"
)

# Keywords that carry no constraint: documentation and identity.
.schema_annotations <- c(
  "$schema", "$id", "$defs", "$comment", "title", "description",
  "default", "examples", "deprecated", "readOnly", "writeOnly"
)

#' Every keyword used anywhere in a JSON Schema
#'
#' Walks a parsed schema and collects the keywords it uses, so that the
#' validator's supported subset can be asserted against the schema it is
#' supposed to validate rather than assumed to cover it.
#'
#' Descending has to distinguish a keyword from a property name: the keys under
#' `properties` and `$defs` are names chosen by the schema author and are not
#' keywords, while the keys under `items`, `additionalProperties` and
#' `propertyNames` are a nested schema's keywords.
#'
#' @param schema A parsed JSON Schema, as [spec_json()] returns it.
#' @return A sorted character vector of keyword names.
#' @noRd
schema_keywords <- function(schema) {
  found <- character()
  walk <- function(node) {
    if (!is.list(node)) {
      return(invisible(NULL))
    }
    names <- names(node)
    if (is.null(names)) {
      lapply(node, walk)
      return(invisible(NULL))
    }
    found <<- c(found, names)
    for (key in names) {
      value <- node[[key]]
      if (key %in% c("properties", "$defs")) {
        # The keys here are property names; their values are schemas.
        lapply(value, walk)
      } else if (key %in% c("enum", "required", "const", "examples", "default")) {
        # Values, not schemas.
      } else {
        walk(value)
      }
    }
    invisible(NULL)
  }
  walk(schema)
  sort(unique(found))
}

#' The JSON type of a parsed value
#'
#' Documents are parsed with `simplifyVector = FALSE` so that the JSON types
#' survive: an object is a named list, an array an unnamed one, and every
#' scalar a length-one vector. The one pair this cannot tell apart on its own is
#' the empty object and the empty array, which differ only by whether `names()`
#' is set.
#'
#' @param x A parsed JSON value.
#' @return One of the JSON Schema type names, `"empty"` for a zero-length
#'   unnamed list, or `"unknown"`.
#' @noRd
json_type <- function(x) {
  if (is.null(x)) {
    return("null")
  }
  if (is.list(x)) {
    if (!is.null(names(x))) {
      return("object")
    }
    # A zero-length unnamed list is how R spells both `{}` and `[]`. Parsing
    # with `simplifyVector = FALSE` keeps them apart -- an empty object arrives
    # with `names()` set -- but a document assembled in R by hand cannot, and
    # `list()` is what anyone writes for both. Reported as neither: see
    # `json_type_matches()`, which accepts it for both.
    return(if (length(x) == 0L) "empty" else "array")
  }
  if (length(x) != 1L) {
    return("unknown")
  }
  if (is.character(x)) {
    return("string")
  }
  if (is.logical(x)) {
    return(if (is.na(x)) "unknown" else "boolean")
  }
  if (is.numeric(x)) {
    # JSON Schema's `integer` is about the value, not the storage: 2.0 is an
    # integer and 2.5 is not.
    return(if (is.finite(x) && x == trunc(x)) "integer" else "number")
  }
  "unknown"
}

#' Whether a parsed value satisfies a JSON Schema `type`
#'
#' @param x A parsed JSON value.
#' @param type One or more JSON Schema type names.
#' @return `TRUE` or `FALSE`.
#' @noRd
json_type_matches <- function(x, type) {
  actual <- json_type(x)
  if (identical(actual, "empty")) {
    # Accepted as either container. It has no members, so no other assertion
    # could have told the two apart or found anything wrong inside -- rejecting
    # it would only produce a false positive on a correct document that was
    # written in R rather than parsed.
    return(any(c("object", "array") %in% type))
  }
  any(vapply(type, function(want) {
    switch(want,
      number = actual %in% c("integer", "number"),
      integer = identical(actual, "integer"),
      identical(actual, want)
    )
  }, logical(1)))
}

#' Resolve a local `$ref`
#'
#' @param ref A JSON Pointer reference, which must be local (`#/...`).
#' @param root The root schema.
#' @return The referenced subschema.
#' @noRd
schema_resolve_ref <- function(ref, root) {
  if (!startsWith(ref, "#/")) {
    stop(
      sprintf(
        "the vendored schema uses a non-local reference (`%s`), which this validator cannot resolve.",
        ref
      ),
      call. = FALSE
    )
  }
  node <- root
  for (token in strsplit(substring(ref, 3L), "/", fixed = TRUE)[[1]]) {
    token <- gsub("~0", "~", gsub("~1", "/", token, fixed = TRUE), fixed = TRUE)
    node <- node[[token]]
    if (is.null(node)) {
      stop(sprintf("the vendored schema has a dangling reference (`%s`).", ref), call. = FALSE)
    }
  }
  node
}

#' Collect every way a document violates a JSON Schema
#'
#' @param x A parsed JSON value.
#' @param schema The subschema to apply.
#' @param root The root schema, for resolving `$ref`.
#' @param path The JSON Pointer of `x`, for the messages.
#' @return A character vector of problems, empty when `x` is valid.
#' @noRd
schema_problems <- function(x, schema, root = schema, path = "") {
  if (isTRUE(schema)) {
    return(character())
  }
  if (isFALSE(schema)) {
    return(sprintf("%s: the schema permits nothing here", schema_path(path)))
  }
  if (!is.null(schema[["$ref"]])) {
    # Every `$ref` in the vendored schema is a bare reference with no sibling
    # assertions, which is the only form handled here.
    return(schema_problems(x, schema_resolve_ref(schema[["$ref"]], root), root, path))
  }

  problems <- character()
  at <- schema_path(path)

  # Which container an empty R list stands for is decided by the schema, so
  # that `minItems` on an array and `required` on an object still bite when the
  # document was written in R rather than parsed. See `json_type()`.
  shape <- json_type(x)
  if (identical(shape, "empty")) {
    declared <- if (is.null(schema$type)) character() else unlist(schema$type, use.names = FALSE)
    shape <- if ("object" %in% declared) {
      "object"
    } else if ("array" %in% declared) {
      "array"
    } else {
      "empty"
    }
  }

  if (!is.null(schema$type)) {
    type <- unlist(schema$type, use.names = FALSE)
    if (!json_type_matches(x, type)) {
      # A wrong type makes every other assertion on this value meaningless, so
      # report it and stop descending rather than pile on consequences.
      return(sprintf(
        "%s: expected %s, got %s", at,
        paste(type, collapse = " or "), json_type(x)
      ))
    }
  }

  if (!is.null(schema$enum)) {
    # Every enum in this schema is an enum of strings, so comparing as
    # character is exact here. A future release that enumerates numbers or
    # booleans would need a type-aware comparison -- and would be caught first
    # by the keyword and shape tests, which read the schema rather than trust
    # this assumption.
    allowed <- unlist(schema$enum, use.names = FALSE)
    if (!(length(x) == 1L && !is.list(x) && as.character(x) %in% as.character(allowed))) {
      problems <- c(problems, sprintf(
        "%s: %s is not one of %s", at,
        format_json_scalar(x), paste(allowed, collapse = ", ")
      ))
    }
  }
  if (!is.null(schema$const) && !identical(unlist(x, use.names = FALSE), unlist(schema$const, use.names = FALSE))) {
    problems <- c(problems, sprintf(
      "%s: %s is not %s", at, format_json_scalar(x), format_json_scalar(schema$const)
    ))
  }

  if (identical(shape, "string")) {
    if (!is.null(schema$pattern) && !grepl(schema$pattern, x, perl = TRUE)) {
      problems <- c(problems, sprintf("%s: \"%s\" does not match /%s/", at, x, schema$pattern))
    }
    if (!is.null(schema$minLength) && nchar(x) < schema$minLength) {
      problems <- c(problems, sprintf("%s: shorter than %d characters", at, schema$minLength))
    }
    if (!is.null(schema$maxLength) && nchar(x) > schema$maxLength) {
      problems <- c(problems, sprintf("%s: longer than %d characters", at, schema$maxLength))
    }
  }

  if (shape %in% c("integer", "number")) {
    if (!is.null(schema$minimum) && x < schema$minimum) {
      problems <- c(problems, sprintf("%s: %s is below the minimum of %s", at, x, schema$minimum))
    }
    if (!is.null(schema$maximum) && x > schema$maximum) {
      problems <- c(problems, sprintf("%s: %s is above the maximum of %s", at, x, schema$maximum))
    }
    if (!is.null(schema$exclusiveMinimum) && x <= schema$exclusiveMinimum) {
      problems <- c(problems, sprintf("%s: %s is not above %s", at, x, schema$exclusiveMinimum))
    }
    if (!is.null(schema$exclusiveMaximum) && x >= schema$exclusiveMaximum) {
      problems <- c(problems, sprintf("%s: %s is not below %s", at, x, schema$exclusiveMaximum))
    }
    if (!is.null(schema$multipleOf) && !isTRUE(all.equal(x / schema$multipleOf, round(x / schema$multipleOf)))) {
      problems <- c(problems, sprintf("%s: %s is not a multiple of %s", at, x, schema$multipleOf))
    }
  }

  if (identical(shape, "array")) {
    if (!is.null(schema$minItems) && length(x) < schema$minItems) {
      problems <- c(problems, sprintf("%s: fewer than %d items", at, schema$minItems))
    }
    if (!is.null(schema$maxItems) && length(x) > schema$maxItems) {
      problems <- c(problems, sprintf("%s: more than %d items", at, schema$maxItems))
    }
    if (isTRUE(schema$uniqueItems)) {
      flat <- vapply(x, format_json_scalar, character(1))
      duplicated_values <- unique(flat[duplicated(flat)])
      if (length(duplicated_values)) {
        problems <- c(problems, sprintf(
          "%s: repeated items (%s), but the items must be unique",
          at, paste(duplicated_values, collapse = ", ")
        ))
      }
    }
    if (!is.null(schema$items)) {
      for (i in seq_along(x)) {
        problems <- c(problems, schema_problems(
          x[[i]], schema$items, root, paste0(path, "/", i - 1L)
        ))
      }
    }
  }

  if (identical(shape, "object")) {
    keys <- names(x)
    if (!is.null(schema$required)) {
      missing <- setdiff(unlist(schema$required, use.names = FALSE), keys)
      if (length(missing)) {
        problems <- c(problems, sprintf(
          "%s: missing required %s", at,
          paste(missing, collapse = ", ")
        ))
      }
    }
    if (!is.null(schema$minProperties) && length(keys) < schema$minProperties) {
      problems <- c(problems, sprintf("%s: fewer than %d properties", at, schema$minProperties))
    }
    if (!is.null(schema$maxProperties) && length(keys) > schema$maxProperties) {
      problems <- c(problems, sprintf("%s: more than %d properties", at, schema$maxProperties))
    }
    if (!is.null(schema$propertyNames)) {
      bad <- keys[vapply(
        keys,
        function(key) length(schema_problems(key, schema$propertyNames, root, path)) > 0L,
        logical(1)
      )]
      if (length(bad)) {
        pattern <- schema$propertyNames$pattern
        problems <- c(problems, sprintf(
          "%s: \"%s\" is not a permitted key%s", at, bad,
          if (is.null(pattern)) "" else sprintf(" (keys must match /%s/)", pattern)
        ))
      }
    }
    declared <- names(schema$properties)
    for (key in intersect(keys, declared)) {
      problems <- c(problems, schema_problems(
        x[[key]], schema$properties[[key]], root, paste0(path, "/", key)
      ))
    }
    extra <- setdiff(keys, declared)
    if (length(extra)) {
      additional <- schema$additionalProperties
      if (isFALSE(additional)) {
        problems <- c(problems, sprintf(
          "%s: %s %s not permitted here", at,
          paste(extra, collapse = ", "),
          if (length(extra) == 1L) "is" else "are"
        ))
      } else if (!is.null(additional) && !isTRUE(additional)) {
        for (key in extra) {
          problems <- c(problems, schema_problems(
            x[[key]], additional, root, paste0(path, "/", key)
          ))
        }
      }
    }
  }

  problems
}

#' A JSON Pointer rendered for a human
#'
#' @param path A JSON Pointer, `""` at the document root.
#' @return The pointer, or `"the document"` at the root.
#' @noRd
schema_path <- function(path) {
  if (!nzchar(path)) "the document" else path
}

#' A parsed JSON value as a short string, for a message
#'
#' @param x A parsed JSON value.
#' @return A length-one character vector.
#' @noRd
format_json_scalar <- function(x) {
  if (is.null(x)) {
    return("null")
  }
  if (is.list(x)) {
    return(sprintf("<%s>", json_type(x)))
  }
  if (is.character(x)) {
    return(sprintf("\"%s\"", x[[1L]]))
  }
  if (is.logical(x)) {
    return(if (isTRUE(x[[1L]])) "true" else "false")
  }
  format(x[[1L]])
}

#' Check a chart document against the published payload schema
#'
#' Validates a parsed chart document against `payload.schema.json` from the
#' vendored specification and returns every way it disagrees, rather than
#' stopping at the first.
#'
#' @section What the schema is and is not:
#' The schema is a **producer** contract: it describes what the engine
#' *writes*. The engine's own importer is deliberately more tolerant -- it
#' accepts missing keys, retired payload-1.x field names and out-of-range
#' numbers, coercing each -- so a document the engine can open will not
#' necessarily validate here. A document that fails this check is therefore not
#' automatically unusable; it is a document the engine did not write, or did not
#' write in the version it claims.
#'
#' @param x A parsed chart document: a named list, as
#'   `jsonlite::fromJSON(simplifyVector = FALSE)` produces. A document parsed
#'   with `simplifyVector = TRUE` has lost the JSON types the schema constrains
#'   and cannot be validated.
#'
#' @return A character vector of problems, each naming the JSON Pointer it was
#'   found at. Empty when the document satisfies the schema.
#'
#' @examples
#' chart <- list(
#'   version = "2.22",
#'   globals = list(wisdomVisible = TRUE),
#'   teeth = list(`16` = list(mobility = "m1"))
#' )
#' validate_payload(chart)
#'
#' # An undeclared value, a tooth number that is not FDI, and a missing key are
#' # all reported together, each at its own path:
#' validate_payload(list(version = "2.22", teeth = list(`99` = list(mobility = "m9"))))
#'
#' @seealso [spec_info()] for which specification release the schema comes from.
#' @export
validate_payload <- function(x) {
  if (!is.list(x)) {
    stop(
      "`x` must be a parsed chart document (a named list), not a ",
      class(x)[[1L]], ".",
      call. = FALSE
    )
  }
  schema_problems(x, spec_json("payload.schema.json"))
}

#' Mark empty containers as objects where the schema says they are objects
#'
#' A zero-length list is how R spells both `{}` and `[]`, and `jsonlite` writes
#' it as `[]`. A chart assembled in R would therefore be written with
#' `"globals": []` and no longer satisfy the contract it claims to. The schema
#' already records which of the two each position is, so the answer is read
#' from it rather than guessed from a hand-kept list of field names: a field
#' added to a future spec release is handled without a change here.
#'
#' Only emptiness is touched. Nothing is added, removed, reordered or coerced.
#'
#' @param x A chart document.
#' @param schema The subschema that applies to `x`.
#' @param root The root schema, for resolving `$ref`.
#' @return `x`, with every empty list in an object position given a names
#'   attribute so that `jsonlite` writes it as `{}`.
#' @noRd
schema_shape_json <- function(x, schema, root = schema) {
  if (is.null(schema) || isTRUE(schema) || isFALSE(schema) || !is.list(x)) {
    return(x)
  }
  if (!is.null(schema[["$ref"]])) {
    return(schema_shape_json(x, schema_resolve_ref(schema[["$ref"]], root), root))
  }
  declared <- if (is.null(schema$type)) character() else unlist(schema$type, use.names = FALSE)
  if (length(x) == 0L) {
    if ("object" %in% declared && is.null(names(x))) {
      names(x) <- character()
    }
    return(x)
  }
  if (is.null(names(x))) {
    if (!is.null(schema$items)) {
      x <- lapply(x, schema_shape_json, schema$items, root)
    }
    return(x)
  }
  for (key in names(x)) {
    sub <- schema$properties[[key]]
    if (is.null(sub)) {
      additional <- schema$additionalProperties
      if (!is.null(additional) && !isTRUE(additional) && !isFALSE(additional)) {
        sub <- additional
      }
    }
    if (!is.null(sub)) {
      # `x[[key]] <- list()` deletes the element; `x[key] <- list(value)` is the
      # only assignment that can store an empty list.
      x[key] <- list(schema_shape_json(x[[key]], sub, root))
    }
  }
  x
}
