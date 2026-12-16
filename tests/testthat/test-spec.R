# The vendored specification is the only thing this package knows about
# dentistry. These tests are about the vendoring itself: that the copy is
# intact, that it reports honestly where it came from, and that asking for
# something it deliberately does not carry says so rather than looking like a
# missing file.

test_that("the vendored specification is intact", {
  expect_true(verify_spec())
})

test_that("it reports the engine release and contract it was pinned to", {
  info <- spec_info()

  expect_identical(info$engine$package, "react-advanced-odontogram")
  expect_match(info$engine$version, "^\\d+\\.\\d+\\.\\d+$")
  # A 40-hex commit, not a branch name: a pin has to name an immutable thing.
  expect_match(info$engine$commit, "^[0-9a-f]{40}$")
  expect_match(info$contract$payloadVersion, "^\\d+\\.\\d+$")
  expect_match(info$contract$axisSpecVersion, "^\\d+\\.\\d+\\.\\d+$")
  expect_identical(info$contract$fhirVersion, "4.0.1")
})

test_that("asking for a published file that is not on disk says which kind it is", {
  # Three different situations, and the caller's next move differs in each. The
  # terminology index is dropped on purpose; the geometry IS vendored but as one
  # derived object rather than 41 files; and an unknown path is a mistake.
  expect_error(spec_file("terminology/.index.json"), "not vendored", fixed = TRUE)
  expect_error(spec_file("terminology/.index.json"), "Hidden file", fixed = TRUE)

  expect_error(spec_file("geometry/11.json"), "built into `geometry.rds`", fixed = TRUE)
  expect_error(spec_file("geometry/11.json"), "tooth_geometry()", fixed = TRUE)

  expect_error(spec_file("no-such-file.json"), "not part of the vendored specification", fixed = TRUE)
  expect_error(spec_file(c("a", "b")), "must be a single file path", fixed = TRUE)
})

test_that("it resolves and parses the files it does vendor", {
  path <- spec_file("axes.json")
  expect_true(file.exists(path))

  axes <- spec_json("axes.json")
  expect_identical(axes$payloadVersion, spec_info()$contract$payloadVersion)
  expect_identical(axes$specVersion, spec_info()$contract$axisSpecVersion)

  # Every published document declares its own shape version, and the manifest
  # restates it. A vendored file from a different release would disagree here
  # rather than much later, in a drawing.
  expect_identical(
    spec_json("anatomy.json")$specVersion, spec_info()$contract$anatomyVersion
  )
  expect_identical(
    geometry_info()$geometry_version, spec_info()$contract$geometryVersion
  )
  expect_identical(
    render_convention()$spec_version, spec_info()$contract$renderVersion
  )
  expect_length(axes$axes, spec_info()$counts$axes)

  # Cached: the spec is installed package data and cannot change under us.
  expect_identical(spec_json("axes.json"), axes)
})

test_that("the integrity check catches a hand-edited spec file", {
  # The check is the only thing standing between a hand-edited value set and a
  # package that quietly implements a contract nobody published. A check that is
  # never shown to fail is not a check, so damage a copy and watch it fail.
  tmp <- withr::local_tempdir()
  file.copy(list.files(spec_root(), full.names = TRUE), tmp, recursive = TRUE)

  target <- file.path(tmp, "axes.json")
  writeLines(sub('"payloadVersion"', '"payloadVERSION"', readLines(target, warn = FALSE)), target)

  expect_error(verify_spec_at(tmp), "bytes differ from the published digest", fixed = TRUE)
  expect_error(verify_spec_at(tmp), "axes.json", fixed = TRUE)
})

test_that("the integrity check catches a vendored file that went missing", {
  tmp <- withr::local_tempdir()
  file.copy(list.files(spec_root(), full.names = TRUE), tmp, recursive = TRUE)

  unlink(file.path(tmp, "terminology", "CodeSystem-odontogram.json"))

  expect_error(verify_spec_at(tmp), "missing on disk", fixed = TRUE)
  expect_error(verify_spec_at(tmp), "CodeSystem-odontogram.json", fixed = TRUE)
})

test_that("the integrity check catches a file nobody accounted for", {
  # A spec release gaining a file that the vendoring script does not know about
  # must fail loudly: silently ignoring it is how a package ends up believing an
  # older contract than the one it claims to implement.
  tmp <- withr::local_tempdir()
  file.copy(list.files(spec_root(), full.names = TRUE), tmp, recursive = TRUE)

  vendored <- jsonlite::fromJSON(file.path(tmp, "VENDORED.json"), simplifyDataFrame = FALSE)
  vendored$vendored <- setdiff(unlist(vendored$vendored), "payload.schema.json")
  writeLines(
    jsonlite::toJSON(vendored, auto_unbox = TRUE, pretty = TRUE),
    file.path(tmp, "VENDORED.json")
  )

  expect_error(verify_spec_at(tmp), "neither vendored nor recorded as omitted", fixed = TRUE)
  expect_error(verify_spec_at(tmp), "payload.schema.json", fixed = TRUE)
})
