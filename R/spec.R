# The vendored specification: provenance, access and integrity.
#
# Everything clinical this package knows comes from here. The files under
# `inst/spec/` are a verbatim copy of a published spec release from the
# React Advanced Odontogram engine, pinned by version and commit, and are
# read-only: `tools/vendor-spec.R` is the only thing that writes them.

# Parsed spec files are cached for the session. The spec cannot change while R
# is running -- it is installed package data -- so re-reading it would only cost
# time.
.spec_cache <- new.env(parent = emptyenv())

#' Where the vendored specification came from
#'
#' Reports the provenance of the clinical specification this package
#' implements: which engine release it was taken from, which commit of that
#' engine produced it, the contract versions it fixes, and which parts of the
#' published release are deliberately not vendored.
#'
#' The specification is published by
#' [React Advanced Odontogram](https://github.com/ZoliQua/React-Advanced-Odontogram)
#' and vendored here at a pinned version. It is not defined by this package, and
#' it is never edited here.
#'
#' @return A list with elements `vendoredFrom`, `vendoredOn`, `engine`,
#'   `contract`, `counts`, `vendored` (the vendored file paths), `derived` (the
#'   files built from published ones rather than copied, each with the digest of
#'   every source it was built from) and `omitted` (the paths that were not
#'   vendored, each with the reason).
#'
#' @examples
#' info <- spec_info()
#' info$engine$version
#' info$contract$payloadVersion
#'
#' @seealso [spec_file()] for the path to a vendored file, [verify_spec()] to
#'   check the vendored copy is intact.
#' @export
spec_info <- function() {
  spec_json("VENDORED.json")
}

#' The directory holding the vendored specification
#'
#' @return The installed `inst/spec` path, or `""` when the package was
#'   installed without it.
#' @noRd
spec_root <- function() {
  system.file("spec", package = "odontogram", mustWork = FALSE)
}

#' Path to a file in the vendored specification
#'
#' Resolves a path inside the vendored spec release, such as `"axes.json"` or
#' `"terminology/CodeSystem-odontogram.json"`.
#'
#' A path that the published release contains but this package deliberately does
#' not vendor raises an error that says so, and why, rather than reporting a
#' missing file -- the two are different problems and only one of them is a bug.
#' A path that WAS vendored, but built into a derived file rather than copied --
#' the tooth geometry -- says that instead, and names the reader to use.
#'
#' @param path A path relative to the root of the spec release, as the release's
#'   own `MANIFEST.json` spells it.
#'
#' @return The absolute path, as a length-one character vector.
#'
#' @examples
#' spec_file("axes.json")
#'
#' @export
spec_file <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    stop("`path` must be a single file path.", call. = FALSE)
  }
  root <- spec_root()
  if (!nzchar(root)) {
    stop(
      "The vendored specification is missing. The package was installed ",
      "without `inst/spec/`; reinstall it, or run `Rscript tools/vendor-spec.R ",
      "<bundle>` from a source checkout.",
      call. = FALSE
    )
  }
  full <- file.path(root, path)
  if (file.exists(full)) {
    return(normalizePath(full, winslash = "/"))
  }
  derived_from <- spec_derivation_for(path)
  if (!is.null(derived_from)) {
    stop(
      sprintf(
        paste0(
          "`%s` is part of the published specification but is not shipped as a file here: ",
          "it was built into `%s` at vendor time.\n%s\nRead it with `tooth_geometry()`."
        ),
        path, derived_from$file, derived_from$reason
      ),
      call. = FALSE
    )
  }
  omitted_reason <- spec_omission_reason(path)
  if (!is.null(omitted_reason)) {
    stop(
      sprintf(
        "`%s` is part of the published specification but is not vendored in this package.\n%s",
        path, omitted_reason
      ),
      call. = FALSE
    )
  }
  stop(
    sprintf(
      "`%s` is not part of the vendored specification (engine %s, payload %s).",
      path, spec_info()$engine$version, spec_info()$contract$payloadVersion
    ),
    call. = FALSE
  )
}

#' Read a JSON file from the vendored specification
#'
#' Parses a vendored spec file and caches the result for the session. The spec
#' is installed package data and cannot change while R is running, so a second
#' read of the same file returns the same parsed object.
#'
#' @param path A path relative to the root of the spec release, as in
#'   [spec_file()].
#' @param simplify_data_frame Whether `jsonlite` should simplify arrays of
#'   objects into data frames. The default, `FALSE`, keeps the document's own
#'   shape, which is what the clinical files need; the few callers that want a
#'   rectangle ask for one explicitly.
#' @param simplify_vector Whether `jsonlite` should collapse JSON arrays of
#'   scalars into R vectors. The default, `TRUE`, is the convenient reading. It
#'   is WRONG for any document that distinguishes a one-element array from a
#'   scalar -- the render contract matches a pattern by containment where it is
#'   a list and by equality where it is a value, and simplified, the two become
#'   the same thing and every single-surface finding matches the wrong rule.
#'
#' @return The parsed document.
#'
#' @examples
#' axes <- spec_json("axes.json")
#' axes$payloadVersion
#' length(axes$axes)
#'
#' @export
spec_json <- function(path, simplify_data_frame = FALSE, simplify_vector = TRUE) {
  key <- paste0(path, "|", isTRUE(simplify_data_frame), "|", isTRUE(simplify_vector))
  if (!is.null(.spec_cache[[key]])) {
    return(.spec_cache[[key]])
  }
  # VENDORED.json is read before `spec_file()` can report a deliberate omission,
  # so it is resolved directly -- otherwise asking for it while it is missing
  # would recurse through `spec_omission_reason()`.
  full <- if (identical(path, "VENDORED.json")) {
    root <- spec_root()
    if (!nzchar(root) || !file.exists(file.path(root, "VENDORED.json"))) {
      stop(
        "The vendored specification is missing its VENDORED.json provenance ",
        "record. Reinstall the package, or re-vendor a spec release with ",
        "`Rscript tools/vendor-spec.R <bundle>`.",
        call. = FALSE
      )
    }
    file.path(root, "VENDORED.json")
  } else {
    spec_file(path)
  }
  parsed <- jsonlite::fromJSON(
    full,
    simplifyVector = isTRUE(simplify_vector),
    simplifyDataFrame = isTRUE(simplify_data_frame),
    simplifyMatrix = FALSE
  )
  assign(key, parsed, envir = .spec_cache)
  parsed
}

#' The derived artifact a published path went into, if any
#'
#' A path that is neither on disk nor omitted may still be part of the contract:
#' the geometry is built into one compressed object at vendor time. Saying so is
#' a different message from "not vendored" and from "no such file", because the
#' caller's next move is different in each case.
#'
#' @param path A path relative to the root of the spec release.
#' @return A list of `file` and `reason`, or `NULL`.
#' @noRd
spec_derivation_for <- function(path) {
  derived <- spec_info()$derived
  if (is.null(derived) || length(derived) == 0L) {
    return(NULL)
  }
  groups <- if (is.data.frame(derived)) {
    lapply(seq_len(nrow(derived)), function(i) as.list(derived[i, , drop = FALSE]))
  } else {
    derived
  }
  for (group in groups) {
    sources <- vapply(group$builtFrom, function(entry) entry$path, character(1L))
    if (path %in% sources) {
      return(list(
        file = unlist(group$file, use.names = FALSE)[[1]],
        reason = unlist(group$reason, use.names = FALSE)[[1]]
      ))
    }
  }
  NULL
}

#' Why a published spec file is not vendored, or `NULL` if it is
#'
#' @param path A path relative to the root of the spec release.
#' @return The documented reason, or `NULL` when `path` was not deliberately
#'   omitted (it may still be absent for some other reason).
#' @noRd

spec_omission_reason <- function(path) {
  omitted <- spec_info()$omitted
  if (is.null(omitted) || length(omitted) == 0L) {
    return(NULL)
  }
  # `jsonlite` simplifies a one-element array of objects to a data frame, so
  # the omission groups arrive either as a list of lists or as rows.
  groups <- if (is.data.frame(omitted)) {
    lapply(seq_len(nrow(omitted)), function(i) as.list(omitted[i, , drop = FALSE]))
  } else {
    omitted
  }
  for (group in groups) {
    paths <- unlist(group$paths, use.names = FALSE)
    prefix <- unlist(group$prefix, use.names = FALSE)[[1]]
    if (path %in% paths || startsWith(path, prefix)) {
      return(unlist(group$reason, use.names = FALSE)[[1]])
    }
  }
  NULL
}

#' Check that the vendored specification is intact
#'
#' Verifies the vendored copy against the spec release's own `MANIFEST.json`:
#' every vendored file is present and its bytes hash to the digest the engine
#' published, every file the release contains is either vendored or recorded as
#' a deliberate omission, and nothing is vendored that the release does not
#' contain.
#'
#' This is what keeps the vendored spec honest. A file edited in place, a file
#' lost in packaging, or a file quietly added by hand all fail here, by name.
#' It runs as part of this package's test suite and is exported so that a user
#' can check an installed copy.
#'
#' @return Invisibly, `TRUE`. Raises an error describing every problem it found
#'   otherwise.
#'
#' @examples
#' verify_spec()
#'
#' @export
verify_spec <- function() {
  root <- spec_root()
  if (!nzchar(root)) {
    stop(
      "The vendored specification is missing: the package was installed ",
      "without `inst/spec/`, so there is nothing to verify.",
      call. = FALSE
    )
  }
  verify_spec_at(root)
}

#' Verify a vendored spec tree at an arbitrary root
#'
#' The body of [verify_spec()]. Separated so the check can be exercised
#' against a deliberately damaged copy -- a check nothing tests is a check
#' nothing is protected by.
#'
#' @param root Directory holding a vendored spec tree.
#' @return Invisibly `TRUE`, or an error listing every problem found.
#' @noRd
verify_spec_at <- function(root) {
  info <- jsonlite::fromJSON(
    file.path(root, "VENDORED.json"),
    simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE
  )
  manifest <- jsonlite::fromJSON(
    file.path(root, "MANIFEST.json"),
    simplifyVector = TRUE, simplifyDataFrame = TRUE, simplifyMatrix = FALSE
  )
  stopifnot(is.data.frame(manifest$files))

  published <- manifest$files$path
  vendored <- unlist(info$vendored, use.names = FALSE)
  omitted <- unlist(
    lapply(
      if (is.data.frame(info$omitted)) {
        lapply(seq_len(nrow(info$omitted)), function(i) as.list(info$omitted[i, , drop = FALSE]))
      } else {
        info$omitted
      },
      function(group) unlist(group$paths, use.names = FALSE)
    ),
    use.names = FALSE
  )
  undigested <- unlist(info$undigested, use.names = FALSE)

  # A derived artifact is neither vendored nor omitted: it is BUILT from
  # published files that are themselves not shipped. It gets its own accounting
  # -- its sources must be published and absent from disk, and the file it
  # produced must still be the bytes the vendor script wrote.
  derived <- if (is.data.frame(info$derived)) {
    lapply(seq_len(nrow(info$derived)), function(i) as.list(info$derived[i, , drop = FALSE]))
  } else {
    info$derived
  }
  derived_sources <- unlist(
    lapply(derived, function(group) {
      vapply(group$builtFrom, function(entry) entry$path, character(1L))
    }),
    use.names = FALSE
  )

  problems <- character()

  unaccounted <- setdiff(published, c(vendored, omitted, derived_sources))
  if (length(unaccounted)) {
    problems <- c(problems, sprintf(
      "published but neither vendored nor recorded as omitted: %s",
      paste(unaccounted, collapse = ", ")
    ))
  }
  unknown <- setdiff(vendored, published)
  if (length(unknown)) {
    problems <- c(problems, sprintf(
      "vendored but not in the published release: %s",
      paste(unknown, collapse = ", ")
    ))
  }
  present_but_omitted <- omitted[file.exists(file.path(root, omitted))]
  if (length(present_but_omitted)) {
    problems <- c(problems, sprintf(
      "recorded as omitted but present on disk: %s",
      paste(present_but_omitted, collapse = ", ")
    ))
  }

  unknown_sources <- setdiff(derived_sources, published)
  if (length(unknown_sources)) {
    problems <- c(problems, sprintf(
      "a derived file was built from paths not in the published release: %s",
      paste(unknown_sources, collapse = ", ")
    ))
  }
  for (group in derived) {
    # The recorded source digests are the engine's, so a reader can re-fetch the
    # published release and confirm the derivation. What this check can prove on
    # its own is narrower and worth being exact about: that the derived file is
    # present and unchanged since it was built.
    full <- file.path(root, group$file)
    if (!file.exists(full)) {
      problems <- c(problems, sprintf("derived but missing on disk: %s", group$file))
      next
    }
    if (!identical(unname(tools::sha256sum(full)), group$sha256)) {
      problems <- c(problems, sprintf(
        "%s differs from the bytes the vendor script wrote (hand-edited, or corrupted in packaging)",
        group$file
      ))
    }
  }

  # One pass over the vendored files, collecting every mismatch rather than
  # stopping at the first -- a packaging accident usually breaks more than one
  # file, and the useful message is the whole list.
  missing <- character()
  altered <- character()
  for (path in intersect(vendored, published)) {
    full <- file.path(root, path)
    if (!file.exists(full)) {
      missing <- c(missing, path)
      next
    }
    expected <- manifest$files$sha256[match(path, published)]
    if (!identical(unname(tools::sha256sum(full)), expected)) {
      altered <- c(altered, path)
    }
  }
  if (length(missing)) {
    problems <- c(problems, sprintf("vendored but missing on disk: %s", paste(missing, collapse = ", ")))
  }
  if (length(altered)) {
    problems <- c(problems, sprintf(
      "bytes differ from the published digest (hand-edited, or corrupted in packaging): %s",
      paste(altered, collapse = ", ")
    ))
  }
  for (path in undigested) {
    if (!file.exists(file.path(root, path))) {
      problems <- c(problems, sprintf("%s is missing", path))
    }
  }

  if (length(problems)) {
    stop(
      sprintf(
        "The vendored specification (engine %s, commit %s) is not intact:\n- %s",
        info$engine$version, substr(info$engine$commit, 1L, 7L),
        paste(problems, collapse = "\n- ")
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}
