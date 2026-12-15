golden_cases <- function() {
  jsonlite::fromJSON(
    spec_file("conformance/roundtrip-golden.json"),
    simplifyVector = FALSE
  )
}

test_that("the engine's own goldens survive a read and a write unchanged", {
  # The conformance test for this package's I/O: four documents the engine
  # wrote, read into R and written back out, must come back the same document.
  # Anything this package renamed, defaulted, coerced or dropped would show up
  # here as a difference.
  for (case in golden_cases()) {
    chart <- suppressWarnings(odontogram_chart(case$parsed, source = case$name))
    written <- jsonlite::fromJSON(write_odontogram(chart), simplifyVector = FALSE)

    expected <- case$parsed
    # The one documented exception: a reader must ignore non-FDI tooth keys.
    # Everything else comes back verbatim, the KEY ORDER included -- filtering
    # here rather than re-sorting is the point, and it is what lets a chart
    # reproduce the document it was read from.
    expected$teeth <- expected$teeth[names(expected$teeth) %in% fdi_teeth()]

    expect_identical(written, expected, info = case$name)
    expect_identical(validate_payload(written), character(), info = case$name)
  }
})

test_that("an empty container comes back as an object, not an array", {
  # `jsonlite` writes `list()` as `[]`, so a chart with no teeth would be
  # written as `"teeth": []` and stop satisfying the contract it claims. Which
  # positions are objects is read from the schema.
  json <- write_odontogram(odontogram_chart(
    list(version = "2.22", globals = list(), teeth = list())
  ))
  expect_identical(json, "{\"version\":\"2.22\",\"globals\":{},\"teeth\":{}}")
  expect_identical(validate_payload(jsonlite::fromJSON(json, simplifyVector = FALSE)), character())
})

test_that("an empty array stays an array", {
  # The same ambiguity in the other direction: a periodontal record's `bop` is
  # an array and an empty one means nothing bled, which is a real reading.
  chart <- read_odontogram(paste0(
    '{"version":"2.22","globals":{},"teeth":{"16":{"perio":{',
    '"pd":{"MB":4},"gm":{"MB":0},"bop":[],"sup":[]}}}}'
  ))
  expect_match(write_odontogram(chart), '"bop":[]', fixed = TRUE)
})

test_that("a path and JSON text are both read, and anything else is named", {
  json <- '{"version":"2.22","globals":{},"teeth":{"16":{"mobility":"m1"}}}'
  from_text <- read_odontogram(json)
  expect_identical(chart_source(from_text), "<json>")

  path <- withr::local_tempfile(fileext = ".json")
  writeLines(json, path)
  from_file <- read_odontogram(path)
  expect_identical(chart_source(from_file), path)
  expect_identical(unclass_chart(from_file), unclass_chart(from_text))

  expect_error(read_odontogram("chart.json"), "neither a readable file nor JSON text")
  expect_error(read_odontogram(42), "a single path or a single JSON string")
  expect_error(read_odontogram(c("a", "b")), "a single path or a single JSON string")
})

test_that("a 1.x document is refused with the reason, not read wrongly", {
  # Payload 1.x renamed its fields on the way to 2.x, and the migration lives
  # in the engine's importer -- it is not part of the published specification
  # and has no conformance vectors. Reimplementing it here from guesswork is
  # exactly the divergence the vendored contract exists to prevent, so a 1.x
  # document is refused and the user is told where to convert it.
  expect_error(
    read_odontogram('{"version":"1.4","globals":{},"teeth":{}}'),
    "payload 1.4 document"
  )
  expect_error(
    read_odontogram('{"version":"1.4","globals":{},"teeth":{}}'),
    "does not migrate it"
  )
  expect_s3_class(read_odontogram('{"version":"2.0","globals":{},"teeth":{}}'), "odontogram_chart")
})

test_that("valid JSON that is not a chart is refused as such", {
  expect_error(read_odontogram("[1, 2, 3]"), "neither a readable file nor JSON text")
  path <- withr::local_tempfile(fileext = ".json")
  writeLines("[1, 2, 3]", path)
  expect_error(read_odontogram(path), "not a chart document")
})

test_that("write_odontogram writes a file and returns its path", {
  chart <- read_odontogram('{"version":"2.22","globals":{},"teeth":{"16":{"mobility":"m1"}}}')
  path <- withr::local_tempfile(fileext = ".json")
  expect_identical(write_odontogram(chart, path), path)
  expect_identical(unclass_chart(read_odontogram(path)), unclass_chart(chart))
})

test_that("write_odontogram refuses anything that is not a chart", {
  expect_error(write_odontogram(list(version = "2.22")), "expected an `odontogram_chart`")
})
