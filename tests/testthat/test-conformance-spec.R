# Coherence of the vendored specification across its artifacts.
#
# `verify_spec()` proves the bytes are the bytes the engine published. These
# tests prove the vendored SET is usable: that the vocabulary, the document
# schema, the terminology and the behavioural vectors describe the same
# contract, and that a half-vendored or mismatched release fails here rather
# than three phases later in an index function.

test_that("the manifest's counts are accounted for, on disk plus on the record", {
  # Every file the release counted is either on disk or named as an omission.
  # Counting only what is on disk would pass just as happily after a file went
  # missing, which is the failure this is here to catch.
  info <- spec_info()

  expect_length(spec_json("axes.json")$axes, info$counts$axes)

  omitted <- unlist(lapply(info$omitted, `[[`, "paths"), use.names = FALSE)
  under <- function(prefix) {
    on_disk <- list.files(file.path(spec_root(), prefix), all.files = TRUE, no.. = TRUE)
    length(on_disk) + sum(startsWith(omitted, paste0(prefix, "/")))
  }

  expect_identical(under("terminology"), info$counts$terminology)
  expect_identical(under("conformance"), info$counts$conformance)
  expect_identical(
    sum(startsWith(omitted, "geometry/")) - 1L, # index.json is not a template
    info$counts$geometryTemplates
  )
})

test_that("the hidden FHIR package index is omitted on the record, not lost", {
  # `R CMD check` reports any hidden file as probably included in error, so this
  # one is dropped deliberately. A glob that silently loses it would look
  # identical from here, which is why the omission is asserted rather than
  # assumed.
  expect_false(file.exists(file.path(spec_root(), "terminology", ".index.json")))
  expect_error(spec_file("terminology/.index.json"), "not vendored", fixed = TRUE)
  expect_error(spec_file("terminology/.index.json"), "Hidden file", fixed = TRUE)
  expect_identical(list.files(spec_root(), all.files = TRUE, recursive = TRUE, pattern = "^\\."), character())
})

test_that("every clinical axis has the value set that codes it", {
  # An axis whose value group has no vendored ValueSet cannot be exported to
  # FHIR. The implication runs one way only: the terminology also publishes
  # aggregate and per-surface sets (`all`, `finding-types`, `fillingSurfaces`
  # and others) that no single axis owns.
  axes <- spec_json("axes.json")$axes
  groups <- unique(Filter(Negate(is.null), lapply(axes, function(a) a$valueGroup)))
  groups <- unlist(groups, use.names = FALSE)
  expect_gt(length(groups), 20L)

  missing <- groups[!file.exists(file.path(
    spec_root(), "terminology", sprintf("ValueSet-odontogram-%s.json", groups)
  ))]
  expect_identical(missing, character())
})

test_that("the terminology package declares the canonical the contract names", {
  cs <- spec_json("terminology/CodeSystem-odontogram.json")
  expect_identical(cs$url, spec_info()$contract$localSystem)
  expect_identical(cs$resourceType, "CodeSystem")

  # The FHIR package's own metadata must agree with the bundle's contract
  # block; these are two statements of the same fact and they can drift.
  pkg <- spec_json("terminology/package.json")
  expect_identical(pkg$canonical, spec_info()$contract$fhirCanonical)
})

test_that("the payload schema describes the payload version the vocabulary declares", {
  schema <- spec_json("payload.schema.json")
  axes <- spec_json("axes.json")

  expect_identical(schema[["$schema"]], "https://json-schema.org/draft/2020-12/schema")
  expect_true(is.list(schema$properties$teeth))
  # The schema does not pin the version to a literal: the engine imports every
  # payload from 1.4 up, so the document only constrains its SHAPE. The
  # vocabulary is where the current number is stated.
  expect_match(schema$properties$version$pattern, "\\\\d\\+\\\\.\\\\d\\+")
  expect_match(axes$payloadVersion, "^\\d+\\.\\d+$")
})

test_that("the periodontal vectors cover every output value of all four axes", {
  # These vectors are the behaviour half of the contract -- the 2017 staging
  # rules are twenty-odd interacting thresholds, not a vocabulary that can be
  # looked up. The R derivation in Phase 2 is held to them, so the file is
  # worth checking before anything depends on it.
  vectors <- spec_json("perio-classification-vectors.json")

  expect_length(vectors$cases, 45L)
  expect_named(vectors$axes, c("diagnosis", "stage", "grade", "extent"), ignore.order = TRUE)

  for (axis in names(vectors$axes)) {
    declared <- unlist(vectors$axes[[axis]], use.names = FALSE)
    produced <- unique(vapply(vectors$cases, function(c) c$expected[[axis]], character(1)))
    expect_identical(
      sort(setdiff(declared, produced)), character(),
      info = sprintf("`%s` declares values no vector produces", axis)
    )
    expect_identical(
      sort(setdiff(produced, declared)), character(),
      info = sprintf("`%s` vectors produce values the axis does not declare", axis)
    )
  }
})

test_that("every periodontal vector carries a complete input", {
  # The engine guarantees each `input` is written out in full -- every tooth,
  # every meta field -- so a second implementation feeds a case verbatim with
  # nothing to reconstruct from a convention. If that ever stops being true the
  # vectors stop being portable, and this is where we find out.
  cases <- spec_json("perio-classification-vectors.json")$cases

  for (case in cases) {
    expect_true(nzchar(case$id))
    expect_true(nzchar(case$why), info = case$id)
    expect_true(length(case$input$teeth) > 0L, info = case$id)
    expect_true(is.list(case$input$meta), info = case$id)
  }
})

test_that("the conformance goldens parse and are shaped as the suites expect", {
  roundtrip <- spec_json("conformance/roundtrip-golden.json")
  expect_length(roundtrip, 4L)
  for (case in roundtrip) {
    expect_true(nzchar(case$name))
    expect_match(case$parsed$version, "^\\d+\\.\\d+$")
    expect_true(is.list(case$parsed$teeth))
  }

  fhir <- spec_json("conformance/fhir-golden.json")
  expect_length(fhir, 4L)
  expect_identical(
    vapply(fhir, function(case) case$name, character(1)),
    vapply(roundtrip, function(case) case$name, character(1))
  )
})

test_that("the round-trip golden still carries the stale version the engine writes", {
  # KNOWN ENGINE DEFECT, pinned on purpose.
  #
  # `parseFhirBundle` stamps an imported chart with a payload version
  # hard-coded at `src/registry/fromFhir.ts:156` instead of reading
  # `PAYLOAD_VERSION`, so a chart that comes back from FHIR claims 2.20 while
  # the engine writes 2.22. The engine's own rule is that the number has one
  # definition and cannot be stated twice; here it is, and it has drifted.
  #
  # Pinning it means this test fails the moment the engine fixes it, which is
  # the signal to re-vendor -- rather than this package silently carrying a
  # golden that no longer matches the implementation it is meant to agree with.
  roundtrip <- spec_json("conformance/roundtrip-golden.json")
  versions <- unique(vapply(roundtrip, function(case) case$parsed$version, character(1)))

  expect_identical(versions, "2.20")
  expect_identical(spec_json("axes.json")$payloadVersion, "2.22")
})
