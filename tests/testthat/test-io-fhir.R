fhir_goldens <- function() {
  jsonlite::fromJSON(spec_file("conformance/fhir-golden.json"), simplifyVector = FALSE)
}
payload_goldens <- function() {
  jsonlite::fromJSON(spec_file("conformance/roundtrip-golden.json"), simplifyVector = FALSE)
}

test_that("the two golden files are the same cases, in the same order", {
  # The conformance test below depends on this pairing, so it is asserted
  # rather than assumed: `roundtrip-golden.json` carries, per case, the
  # document the engine's own FHIR importer produced from the bundle of the
  # same name in `fhir-golden.json`. The spec bundle's README does not state
  # the relationship; the payload version it stamps does -- every `parsed`
  # carries the version the importer hard-codes, not the one `exportStatus()`
  # writes.
  expect_identical(
    vapply(fhir_goldens(), function(case) case$name, character(1)),
    vapply(payload_goldens(), function(case) case$name, character(1))
  )
})

test_that("every golden bundle rebuilds into the engine's own import output", {
  # The conformance test for `read_fhir()`: four bundles the engine exported,
  # read back in R, must produce exactly the documents the engine's own
  # importer produced from them -- same fields, same values, same key order.
  fhir <- fhir_goldens()
  payload <- payload_goldens()
  schema <- spec_json("payload.schema.json")

  for (i in seq_along(fhir)) {
    got <- fhir_to_payload(fhir[[i]]$bundle)
    expect_identical(got$unmapped, character(), info = fhir[[i]]$name)

    want <- payload[[i]]$parsed
    # The engine stamps an imported chart with a payload version hard-coded in
    # its importer rather than reading the contract's; that defect is pinned by
    # its own test in test-conformance-spec.R, and is the one field here that
    # is expected to differ.
    want$version <- spec_json("axes.json")$payloadVersion
    want$teeth <- want$teeth[intersect(c(fdi_teeth(), names(want$teeth)), names(want$teeth))]
    want <- schema_shape_json(want, schema)

    expect_identical(got$document, want, info = fhir[[i]]$name)
  }
})

test_that("the version this package writes is the contract's, not the engine's stale one", {
  parsed <- payload_goldens()[[1]]$parsed
  expect_identical(parsed$version, "2.20")
  expect_identical(
    fhir_to_payload(fhir_goldens()[[1]]$bundle)$document$version,
    spec_json("axes.json")$payloadVersion
  )
})

test_that("a primary tooth comes back to the slot the payload keys it under", {
  # The exporter renumbers a tooth charted as primary to its ISO 3950 primary
  # number, because that is what the number means outside the chart: tooth 14
  # charted as `milktooth` leaves as body site 54. The payload keys every tooth
  # under its permanent slot, so it has to come back. Reading the bundle
  # without this gives a tooth "54", which the schema rejects outright.
  mixed <- fhir_goldens()[[3]]
  sites <- vapply(
    Filter(
      function(entry) identical(entry$resource$resourceType, "Observation"),
      mixed$bundle$entry
    ),
    function(entry) coding_code(entry$resource$bodySite, "urn:iso:std:iso:3950"),
    character(1)
  )
  expect_true("54" %in% sites)
  expect_false("14" %in% sites)

  document <- fhir_to_payload(mixed$bundle)$document
  expect_identical(document$teeth$`14`$toothSelection, "milktooth")
  expect_null(document$teeth$`54`)
})

test_that("only a valid primary number is renumbered", {
  expect_identical(fdi_from_iso3950("54"), "14")
  expect_identical(fdi_from_iso3950("85"), "45")
  expect_identical(fdi_from_iso3950("61"), "21")
  # Permanent numbers pass through ...
  expect_identical(fdi_from_iso3950("18"), "18")
  # ... and so does anything that is neither, to be dropped by the chart rather
  # than renumbered into a tooth it is not. The conformance fixtures contain
  # exactly such a key.
  expect_identical(fdi_from_iso3950("50"), "50")
  expect_identical(fdi_from_iso3950("56"), "56")
})

test_that("the non-FDI fixture key survives to be dropped, not renumbered", {
  chart <- suppressWarnings(read_fhir(fhir_goldens()[[3]]$bundle))
  expect_identical(chart_dropped(chart), "50")
  expect_false("10" %in% names(chart$teeth))
})

test_that("component targets name fields the payload schema really has", {
  # The axis registry publishes the finding and value codes but not where an
  # Observation's components write their values, so that one link is an
  # explicit list. This is what stops it from naming a field that does not
  # exist, or from going stale against the schema.
  tooth <- spec_json("payload.schema.json")$`$defs`$tooth$properties
  for (axis in names(.fhir_component_targets)) {
    target <- .fhir_component_targets[[axis]]
    expect_true(axis %in% odontogram_axes()$axis, info = axis)
    expect_true(target$field %in% names(tooth), info = axis)
    expect_true(target$key %in% c("surface", "verbatim"), info = axis)
    expect_true(target$value %in% c("integer", "code"), info = axis)
  }
})

test_that("no axis the goldens exercise with components is missing a target", {
  # If a future spec release exports components for an axis that is not in the
  # list, its detail would be read as a bare set membership and the values
  # silently lost. This is the test that notices.
  axes <- odontogram_axes()
  local_system <- spec_json("axes.json")$localSystem
  with_components <- character()
  for (case in fhir_goldens()) {
    for (entry in case$bundle$entry) {
      resource <- entry$resource
      if (!identical(resource$resourceType, "Observation")) next
      if (length(resource$component) == 0L) next
      finding <- coding_code(resource$code, local_system)
      row <- match(finding, axes$finding_code)
      if (!is.na(row)) with_components <- c(with_components, axes$axis[row])
    }
  }
  expect_setequal(unique(with_components), names(.fhir_component_targets))
})

test_that("derived Conditions are not read back as findings", {
  # The engine computes Conditions from the findings on export. Reading them
  # back would duplicate what the findings already say -- and a diagnosis read
  # as a finding is a finding nobody charted.
  mixed <- fhir_goldens()[[3]]
  conditions <- Filter(
    function(entry) identical(entry$resource$resourceType, "Condition"),
    mixed$bundle$entry
  )
  expect_gt(length(conditions), 0L)
  document <- fhir_to_payload(mixed$bundle)$document
  expect_null(document$teeth$`17`$dxOverrides)
  expect_identical(document$teeth$`17`$toothSelection, "no-tooth-after-extraction")
})

test_that("an edentulous arch is read as a chart-wide flag", {
  document <- fhir_to_payload(fhir_goldens()[[2]]$bundle)$document
  expect_true(document$globals$edentulous)
  expect_length(document$teeth, 0L)
})

test_that("a finding code the specification does not declare is reported, not dropped", {
  bundle <- list(
    resourceType = "Bundle", type = "collection",
    entry = list(list(resource = list(
      resourceType = "Observation",
      code = list(coding = list(list(
        system = spec_json("axes.json")$localSystem,
        code = "tooth-telepathy"
      ))),
      bodySite = list(coding = list(list(system = "urn:iso:std:iso:3950", code = "16"))),
      valueBoolean = TRUE
    )))
  )
  expect_identical(fhir_to_payload(bundle)$unmapped, "tooth-telepathy")
  expect_warning(read_fhir(bundle), "does not declare")
  expect_warning(read_fhir(bundle), "tooth-telepathy")
})

test_that("an Observation coded only in another system is left alone", {
  # A bundle from a FHIR server may carry Observations that are nothing to do
  # with this chart. They are not findings of an unknown axis; they are not
  # findings of this chart at all.
  bundle <- list(
    resourceType = "Bundle", type = "collection",
    entry = list(list(resource = list(
      resourceType = "Observation",
      code = list(coding = list(list(system = "http://loinc.org", code = "8302-2"))),
      valueInteger = 180L
    )))
  )
  parsed <- fhir_to_payload(bundle)
  expect_identical(parsed$unmapped, character())
  expect_length(parsed$document$teeth, 0L)
})

test_that("read_fhir takes a path, JSON text or a parsed bundle", {
  bundle <- fhir_goldens()[[2]]$bundle
  from_list <- read_fhir(bundle)
  expect_identical(chart_source(from_list), "<bundle>")

  json <- jsonlite::toJSON(bundle, auto_unbox = TRUE)
  from_text <- read_fhir(as.character(json))
  expect_identical(unclass_chart(from_text), unclass_chart(from_list))

  path <- withr::local_tempfile(fileext = ".json")
  writeLines(as.character(json), path)
  expect_identical(chart_source(read_fhir(path)), path)
})

test_that("read_fhir refuses something that is not a bundle", {
  expect_error(read_fhir(list(resourceType = "Patient")), "not a FHIR Bundle")
  expect_error(read_fhir(list()), "not a FHIR Bundle")
  expect_error(read_fhir("bundle.json"), "neither a readable file nor JSON text")
  expect_error(read_fhir(42), "a path, a JSON string, or a parsed bundle")
})

test_that("a rebuilt chart satisfies the payload schema", {
  # Reading a bundle produces a document, and a document this package produces
  # has to be one the engine could read back.
  for (case in fhir_goldens()) {
    document <- fhir_to_payload(case$bundle)$document
    problems <- validate_payload(document)
    # The one permitted disagreement is the fixture generator's non-FDI key.
    expect_true(
      all(grepl("is not a permitted key", problems)),
      info = paste(case$name, paste(problems, collapse = "; "))
    )
  }
})
