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
    # its own test in test-conformance-spec.R, and is the ONE field here that is
    # expected to differ. Nothing else is normalised -- not even the tooth key
    # order, and not the published golden's non-FDI `"50"` key, which this
    # function passes through for `odontogram_chart()` to drop and record.
    want$version <- spec_json("axes.json")$payloadVersion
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

# --- the periodontal half ------------------------------------------------

test_that("every LOINC and local component code this package looks for is really used", {
  # None of these codes are published: `axes.json` carries the axis vocabulary,
  # not the wire format of the bespoke periodontal path, so they are read from
  # the goldens and written down in `io-fhir-perio.R`. A code mistyped there
  # imports nothing and fails nothing -- the panel simply yields no measure --
  # which is exactly the kind of silence this asserts against.
  wire <- jsonlite::toJSON(spec_json("conformance/fhir-golden.json"), auto_unbox = TRUE)
  for (code in unlist(.loinc_perio)) {
    expect_true(grepl(paste0('"', code, '"'), wire, fixed = TRUE), info = code)
  }
  for (code in names(.local_perio_components)) {
    expect_true(grepl(paste0('"', code, '"'), wire, fixed = TRUE), info = code)
  }
  expect_true(grepl(.component_bodysite_url, wire, fixed = TRUE))
})

test_that("suppuration does not survive a FHIR round trip", {
  # The specification's one deliberate periodontal loss: `sup` is exported
  # nowhere, so a reader cannot invent it. The `perio` fixture charts it on two
  # teeth precisely so that this is published rather than merely true.
  charted <- payload_goldens()
  fixture <- Filter(function(case) identical(case$name, "perio"), charted)[[1L]]$parsed
  expect_false(any(grepl('"sup"', jsonlite::toJSON(fixture, auto_unbox = TRUE), fixed = TRUE)))

  bundle <- Filter(function(case) identical(case$name, "perio"), fhir_goldens())[[1L]]$bundle
  document <- fhir_to_payload(bundle)$document
  for (record in document$teeth) {
    expect_null(record$perio$sup)
  }
})

test_that("the gingival margin comes back signed, and a margin of zero stays absent", {
  bundle <- Filter(function(case) identical(case$name, "perio"), fhir_goldens())[[1L]]$bundle
  perio <- fhir_to_payload(bundle)$document$teeth$`16`$perio

  # Charted as MB +2, B -1, DB +3, ML 0, L 0, DL +1. The margin is reconstructed
  # from CAL, which is signed, so the pseudopocket at B survives; the two zeros
  # are indistinguishable from "never recorded" and are left out rather than
  # written back as measured zeros.
  expect_identical(perio$gm$MB, 2L)
  expect_identical(perio$gm$B, -1L)
  expect_identical(perio$gm$DB, 3L)
  expect_identical(perio$gm$DL, 1L)
  expect_null(perio$gm$ML)
  expect_null(perio$gm$L)
  # Every site keeps its depth, zeros included.
  expect_identical(unlist(perio$pd[.perio_sites]), c(MB = 5L, B = 3L, DB = 6L, ML = 4L, L = 3L, DL = 5L))
})

test_that("bleeding is kept only for sites that were probed", {
  # A site cannot bleed if it was never probed. The engine ignores such a site
  # on the way out, so a bundle never carries one -- this asserts the reader
  # would not accept it either.
  bundle <- list(entry = list(list(resource = list(
    resourceType = "Observation", status = "final",
    code = list(coding = list(list(system = .loinc_system, code = .loinc_perio$panel))),
    bodySite = list(coding = list(list(system = "urn:iso:std:iso:3950", code = "16"))),
    component = list(
      perio_component(.loinc_perio$pd, "perio-site:MB", quantity = 4),
      perio_component(NULL, "perio-site:DB", boolean = TRUE, local = "perio-bop"),
      perio_component(NULL, "perio-site:MB", boolean = TRUE, local = "perio-bop")
    )
  ))))
  perio <- fhir_to_payload(bundle)$document$teeth$`16`$perio
  expect_identical(perio$bop, list("MB"))
})

test_that("the case block comes back only as far as FHIR carries it", {
  # Four of the seven case fields have evidence Observations; age, teeth lost to
  # periodontitis and maximum bone loss have none, and are lost. A consumer that
  # re-derives the 2017 grade from an imported bundle is therefore working from
  # less than the chart was staged with -- which is worth publishing, not
  # discovering.
  bundle <- Filter(function(case) identical(case$name, "perio-staged"), fhir_goldens())[[1L]]$bundle
  case <- fhir_to_payload(bundle)$document$case

  expect_identical(names(case), c("smokingStatus", "cigarettesPerDay", "hba1c", "diabetesStatus"))
  expect_identical(case$smokingStatus, "current")
  expect_identical(case$cigarettesPerDay, 15L)
  expect_identical(case$diabetesStatus, "present")
  expect_identical(case$hba1c, 7.8)
})

test_that("HbA1c is converted from IFCC and refused when the unit is unreadable", {
  # A normal IFCC 42 mmol/mol read as 42 % is a healthy patient turned grade C.
  expect_identical(hba1c_percent(list(value = 42, code = "mmol/mol")), 6.0)
  expect_identical(hba1c_percent(list(value = 7.8, code = "%")), 7.8)
  expect_identical(hba1c_percent(list(value = 7.8, unit = "percent")), 7.8)
  # Unlabelled: taken as percent only where a percentage can be.
  expect_identical(hba1c_percent(list(value = 7.8)), 7.8)
  expect_identical(hba1c_percent(list(value = 42)), NA_real_)
  # A unit we cannot interpret is never guessed at.
  expect_identical(hba1c_percent(list(value = 7.8, code = "mg/dL")), NA_real_)
  expect_identical(hba1c_percent(list(value = NULL)), NA_real_)
})

test_that("an Observation marked entered-in-error is not read as a measurement", {
  panel <- list(resource = list(
    resourceType = "Observation", status = "entered-in-error",
    code = list(coding = list(list(system = .loinc_system, code = .loinc_perio$panel))),
    bodySite = list(coding = list(list(system = "urn:iso:std:iso:3950", code = "16"))),
    component = list(perio_component(.loinc_perio$pd, "perio-site:MB", quantity = 4))
  ))
  expect_length(fhir_to_payload(list(entry = list(panel)))$document$teeth, 0L)

  panel$resource$status <- "final"
  expect_identical(fhir_to_payload(list(entry = list(panel)))$document$teeth$`16`$perio$pd$MB, 4L)
})

test_that("a panel carrying nothing readable creates no tooth record", {
  # An empty record would claim the tooth was charted when nothing about it came
  # through -- the difference between "probed and healthy" and "not probed",
  # which is the one distinction this whole specification is built on.
  bundle <- list(entry = list(list(resource = list(
    resourceType = "Observation", status = "final",
    code = list(coding = list(list(system = .loinc_system, code = .loinc_perio$panel))),
    bodySite = list(coding = list(list(system = "urn:iso:std:iso:3950", code = "16"))),
    component = list(perio_component("99999-9", "perio-site:MB", quantity = 4))
  ))))
  expect_length(fhir_to_payload(bundle)$document$teeth, 0L)
})

test_that("a tooth split across several panels is merged, not overwritten", {
  # The engine writes one panel per tooth. Nothing in FHIR stops an exporter
  # from writing one per site, and overwriting would keep only the last.
  panel <- function(site, depth) list(resource = list(
    resourceType = "Observation", status = "final",
    code = list(coding = list(list(system = .loinc_system, code = .loinc_perio$panel))),
    bodySite = list(coding = list(list(system = "urn:iso:std:iso:3950", code = "16"))),
    component = list(perio_component(.loinc_perio$pd, paste0("perio-site:", site), quantity = depth))
  ))
  perio <- fhir_to_payload(list(entry = list(panel("MB", 4), panel("DB", 6))))$document$teeth$`16`$perio
  expect_identical(unlist(perio$pd), c(MB = 4L, DB = 6L))
})

test_that("a half-millimetre probing depth is rounded, not dropped", {
  # Forwarding 3.5 verbatim makes the engine refuse the site, which takes its
  # margin and its bleeding with it: a site has no parts without a depth.
  bundle <- list(entry = list(list(resource = list(
    resourceType = "Observation", status = "final",
    code = list(coding = list(list(system = .loinc_system, code = .loinc_perio$panel))),
    bodySite = list(coding = list(list(system = "urn:iso:std:iso:3950", code = "16"))),
    component = list(perio_component(.loinc_perio$pd, "perio-site:MB", quantity = 3.5))
  ))))
  expect_identical(fhir_to_payload(bundle)$document$teeth$`16`$perio$pd$MB, 4L)
})

test_that("CAL decides the margin even when a recession component disagrees", {
  # On a bundle the engine wrote the two can never disagree, so this rule is
  # invisible there -- and a reader that preferred the recession component would
  # pass every golden. It matters on a foreign bundle: recession is emitted only
  # for a positive margin, so preferring it silently turns a pseudopocket into a
  # recession and inflates the attachment loss the site really has.
  bundle <- list(entry = list(list(resource = list(
    resourceType = "Observation", status = "final",
    code = list(coding = list(list(system = .loinc_system, code = .loinc_perio$panel))),
    bodySite = list(coding = list(list(system = "urn:iso:std:iso:3950", code = "16"))),
    component = list(
      perio_component(.loinc_perio$pd, "perio-site:MB", quantity = 5),
      perio_component(.loinc_perio$cal, "perio-site:MB", quantity = 3),
      perio_component(.loinc_perio$recession, "perio-site:MB", quantity = 2)
    )
  ))))
  # CAL 3 against a depth of 5 is a 2 mm pseudopocket, not 2 mm of recession.
  expect_identical(fhir_to_payload(bundle)$document$teeth$`16`$perio$gm$MB, -2L)
})
