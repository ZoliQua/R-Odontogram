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

# `geometry/` is 8.3 MiB of flattened tooth outlines across 41 JSON files. It is
# the one part of the release this package does not ship verbatim: vendored raw
# it would be larger than everything else in the package put together, and
# parsing it at draw time would cost a second or more per chart. Instead the
# files are verified against the manifest, parsed once HERE, and written as a
# single xz-compressed `geometry.rds` whose rings are already the numeric
# matrices `grid::polygonGrob` wants.
#
# The chain of custody is what makes that safe, and it is recorded rather than
# assumed: manifest digest -> verified JSON bytes -> this conversion -> the
# digest of the file it produced. `VENDORED.json` keeps the digest of every
# JSON it was built from, so anyone can re-fetch the published release and
# confirm the derived file came from exactly those bytes; `verify_spec()`
# checks the derived file still matches what this script wrote.
DERIVED <- list(
  list(
    prefix = "geometry/",
    file = "geometry.rds",
    reason = paste(
      "Built at vendor time from the published JSON rather than vendored",
      "verbatim: 41 files and 8.3 MiB of polygon rings, parsed once here into",
      "numeric matrices and xz-compressed. The digest of every source file is",
      "recorded under `builtFrom`, so the derivation is auditable against the",
      "published release."
    )
  )
)

OMISSIONS <- list(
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

# Parse the published geometry into the one object `geometry.rds` holds.
#
# The conversion is deliberately the smallest one that serves the purpose: each
# template document is kept EXACTLY as published, except that a ring's list of
# [x, y] pairs becomes an n x 2 numeric matrix -- which is what
# `grid::polygonGrob` takes, and what makes the file a tenth of the size of the
# JSON it came from. Nothing is renamed, reordered, merged or dropped, so the
# object can be audited against the published JSON by eye.
#
# `index.json` rides along under `$index`. Its per-template layer, shape, ring
# and point counts are the engine's own tally of what it wrote, which is what
# lets the package's tests check this conversion against the publisher rather
# than against itself.
build_geometry <- function(bundle, paths) {
  index_path <- paths[basename(paths) == "index.json"]
  if (length(index_path) != 1L) {
    stop("expected exactly one geometry index, found ", length(index_path), call. = FALSE)
  }
  index <- jsonlite::fromJSON(
    file.path(bundle, index_path),
    simplifyVector = TRUE, simplifyDataFrame = TRUE, simplifyMatrix = FALSE
  )

  templates <- list()
  for (path in setdiff(paths, index_path)) {
    doc <- jsonlite::fromJSON(
      file.path(bundle, path),
      simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE
    )
    doc$shapes <- lapply(doc$shapes, function(shape) {
      shape$rings <- lapply(shape$rings, function(ring) {
        flat <- as.numeric(unlist(ring$points, use.names = FALSE))
        if (length(flat) %% 2L != 0L || anyNA(flat)) {
          stop(sprintf("%s: a ring's points are not pairs of numbers", path), call. = FALSE)
        }
        ring$points <- matrix(
          flat,
          ncol = 2L, byrow = TRUE,
          dimnames = list(NULL, c("x", "y"))
        )
        ring
      })
      shape
    })
    templates[[doc$template]] <- doc
  }

  # Ascending template order, so the object does not depend on the order the
  # manifest happened to list the files in.
  list(index = index, templates = templates[order(names(templates))])
}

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

derived_groups <- lapply(DERIVED, function(rule) {
  hit <- paths[startsWith(paths, rule$prefix)]
  if (length(hit) == 0L) {
    stop(sprintf("no published file matches the derived rule `%s`", rule$prefix), call. = FALSE)
  }
  c(rule, list(paths = hit))
})
derived_sources <- unlist(lapply(derived_groups, `[[`, "paths"), use.names = FALSE)

overlap <- intersect(omitted, derived_sources)
if (length(overlap)) {
  stop("a file is both omitted and a derivation source: ", paste(overlap, collapse = ", "), call. = FALSE)
}

taken <- setdiff(paths, c(omitted, derived_sources))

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

# The derived artifacts. Each source file is checked against the manifest BEFORE
# it is parsed, so the conversion can only ever have seen the published bytes.
built <- lapply(derived_groups, function(group) {
  for (path in group$paths) {
    expected <- manifest$files$sha256[match(path, paths)]
    got <- unname(tools::sha256sum(file.path(bundle, path)))
    if (!identical(got, expected)) {
      stop(sprintf("%s: bundle bytes do not match the manifest digest", path), call. = FALSE)
    }
  }
  out <- file.path(dest, group$file)
  object <- build_geometry(bundle, group$paths)
  saveRDS(object, out, compress = "xz", version = 2L)
  list(
    file = group$file,
    sha256 = unname(tools::sha256sum(out)),
    bytes = unname(file.size(out)),
    reason = group$reason,
    builtFrom = lapply(group$paths, function(path) {
      list(path = path, sha256 = manifest$files$sha256[match(path, paths)])
    })
  )
})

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
  derived = built,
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
for (b in built) {
  cat(sprintf(
    "  derived %s from %d published files (%.1f MiB)\n",
    b$file, length(b$builtFrom), b$bytes / 1024^2
  ))
}
