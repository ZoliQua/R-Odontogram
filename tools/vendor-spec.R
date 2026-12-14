#!/usr/bin/env Rscript
#
# Vendor a published odontogram spec release into inst/spec/.
#
#   Rscript tools/vendor-spec.R <path-to-unpacked-spec-bundle>
#
# The bundle is produced by the engine's `npm run spec:bundle` and attached to
# every `v*` release as `odontogram-spec-<version>.tar.gz`.
#
# Nothing under inst/spec/ is ever hand-edited; this script is the only way it
# changes. It copies the bundle's files verbatim and writes VENDORED.json,
# which records where they came from, their digests as the bundle's own
# MANIFEST.json states them, and -- explicitly -- every bundle file that was
# deliberately NOT vendored. `verify_spec()` checks all three, so a file that
# goes missing or is edited in place fails a test instead of quietly changing
# what this package believes the contract to be.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) {
  stop("usage: Rscript tools/vendor-spec.R <path-to-unpacked-spec-bundle>", call. = FALSE)
}
bundle <- normalizePath(args[[1]], mustWork = TRUE)
if (!dir.exists(file.path(getwd(), "R"))) {
  stop("run this from the package root", call. = FALSE)
}
dest <- file.path(getwd(), "inst", "spec")

# `geometry/` is 8.3 MiB of flattened tooth outlines. It is not vendored yet:
# it is Phase 3 (graphics) material, and how to ship it without breaking CRAN's
# size expectations is an open decision -- verbatim JSON, or one compressed
# serialized object built at vendor time. Omitting it is recorded rather than
# silent, and `verify_spec()` asserts the omission is exactly this and nothing
# else.
OMISSIONS <- list(
  list(
    prefix = "geometry/",
    reason = paste(
      "Deferred to Phase 3 (graphics). 8.3 MiB of flattened polygon rings;",
      "the shipping format is an open decision (verbatim JSON vs a compressed",
      "serialized object), so it is not vendored until the drawing code needs it."
    )
  ),
  # `.index.json` is the HL7 FHIR package format's generated content index. It
  # is a hidden file, and `R CMD check` reports any hidden file as "most likely
  # included in error" -- a note CRAN will ask about. Nothing in this package
  # reads it: the ValueSets are resolved by filename from the axis value group.
  # So it is dropped, but dropped on the record, which is the whole point of
  # this file: a glob that silently loses it is exactly the accident the
  # engine's own bundle test was written to catch.
  list(
    prefix = "terminology/.index.json",
    reason = paste(
      "Hidden file. It is the FHIR package format's generated content index,",
      "which this package never reads, and `R CMD check` reports any hidden",
      "file as probably included in error. Take the terminology package from",
      "an engine release if you need it complete."
    )
  )
)

manifest <- jsonlite::fromJSON(
  file.path(bundle, "MANIFEST.json"),
  simplifyVector = TRUE, simplifyDataFrame = TRUE
)
stopifnot(is.data.frame(manifest$files), nrow(manifest$files) > 0L)

paths <- manifest$files$path
omission_groups <- lapply(OMISSIONS, function(rule) {
  hit <- paths[startsWith(paths, rule$prefix)]
  if (length(hit) == 0L) {
    stop(sprintf("no published file matches the omission rule `%s`", rule$prefix), call. = FALSE)
  }
  list(prefix = rule$prefix, paths = hit, reason = rule$reason)
})
omitted <- unlist(lapply(omission_groups, `[[`, "paths"), use.names = FALSE)
taken <- setdiff(paths, omitted)

unlink(dest, recursive = TRUE)
dir.create(dest, recursive = TRUE, showWarnings = FALSE)

for (i in seq_along(taken)) {
  src <- file.path(bundle, taken[[i]])
  out <- file.path(dest, taken[[i]])
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(src, out, overwrite = TRUE)) {
    stop("could not copy ", taken[[i]], call. = FALSE)
  }
  expected <- manifest$files$sha256[match(taken[[i]], paths)]
  got <- unname(tools::sha256sum(out))
  if (!identical(got, expected)) {
    stop(sprintf("%s: copied bytes do not match the manifest digest", taken[[i]]), call. = FALSE)
  }
}

# The manifest digests neither itself nor the bundle README, so they are copied
# without one and are excluded from the integrity check by name.
for (extra in c("MANIFEST.json", "README.md")) {
  file.copy(file.path(bundle, extra), file.path(dest, extra), overwrite = TRUE)
}

vendored <- list(
  vendoredFrom = basename(bundle),
  vendoredOn = format(Sys.Date()),
  engine = manifest$engine,
  contract = manifest$contract,
  counts = manifest$counts,
  undigested = c("MANIFEST.json", "README.md"),
  vendored = taken,
  omitted = omission_groups
)
writeLines(
  jsonlite::toJSON(vendored, auto_unbox = TRUE, pretty = TRUE),
  file.path(dest, "VENDORED.json")
)

cat(sprintf(
  "vendored %d of %d files from %s (engine %s, commit %s, payload %s); omitted %d: %s\n",
  length(taken), length(paths), basename(bundle),
  manifest$engine$version, substr(manifest$engine$commit, 1, 7),
  manifest$contract$payloadVersion, length(omitted),
  paste(vapply(omission_groups, function(g) sprintf("%s (%d)", g$prefix, length(g$paths)),
               character(1)), collapse = ", ")
))
