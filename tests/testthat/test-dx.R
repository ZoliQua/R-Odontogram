# The per-tooth diagnosis derivation, held to the specification's own vectors.
#
# The codes are data and are read from the spec; the RULES are implemented in R
# and could drift from the engine's with nothing to say so. That is what the
# published vectors are for, and running all 57 of them is the only claim this
# package makes that its diagnoses are the engine's diagnoses.

dx_cases <- function() spec_json("dx-diagnoses.json")$cases

test_that("every published derivation vector reproduces, case by case", {
  cases <- dx_cases()
  expect_gt(length(cases), 50L)
  for (case in cases) {
    expect_identical(
      dx_derive(case$input$teeth),
      lapply(case$expected, function(e) {
        entry <- list(toothNo = json_scalar_chr(e$toothNo), key = json_scalar_chr(e$key))
        if (!is.null(e$detail)) {
          entry$detail <- list(
            depth = if (is.null(e$detail$depth)) NULL else json_scalar_chr(e$detail$depth),
            surface = if (is.null(e$detail$surface)) NULL else json_scalar_chr(e$detail$surface)
          )
        }
        entry
      }),
      info = json_scalar_chr(case$id)
    )
  }
})

test_that("the catalog is the specification's, with nothing retyped", {
  codes <- odontogram_diagnosis_codes()
  spec <- spec_json("dx-diagnoses.json")$codes
  expect_identical(codes$key, names(spec))
  for (i in seq_len(nrow(codes))) {
    entry <- spec[[codes$key[i]]]
    # `[[` and not `$` -- see the partial-matching test below.
    expect_identical(codes$icd10[i], json_scalar_chr(entry[["icd10"]]), info = codes$key[i])
    expect_identical(codes$icd10_display[i], json_scalar_chr(entry[["icd10Display"]]), info = codes$key[i])
    expect_identical(codes$snomed[i], json_scalar_chr(entry[["snomed"]]), info = codes$key[i])
  }
})

test_that("the two uncoded peri-implant diagnoses are reported as uncoded, not dropped", {
  # They are real diagnoses that ICD-10 has no code for. Saying so is the point:
  # `NA` here is "the disease exists and the classification does not", and a
  # FHIR export emits no Condition for them.
  codes <- odontogram_diagnosis_codes()
  uncoded <- codes$key[is.na(codes$icd10)]
  expect_setequal(uncoded, c("periImplantMucositis", "periImplantitis"))
  for (key in uncoded) expect_null(dx_who_coding(key))

  chart <- odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`46` = list(toothSelection = "implant", periImplant = "mucositis"))
  ))
  got <- odontogram_diagnoses(chart)
  expect_identical(got$key, "periImplantMucositis")
  expect_true(is.na(got$icd10))
})

test_that("the two periodontal diagnoses are not derived per tooth", {
  codes <- odontogram_diagnosis_codes()
  expect_setequal(codes$key[!codes$per_tooth], c("periodontitis", "gingivitis"))
  # …and no vector derives them, which is what makes the flag true rather than
  # merely declared.
  derived <- unlist(lapply(dx_cases(), function(c) {
    vapply(c$expected, function(e) json_scalar_chr(e$key), character(1L))
  }), use.names = FALSE)
  expect_false(any(c("periodontitis", "gingivitis") %in% derived))
})

test_that("the caries code is refined by depth, and left unrefined without it", {
  # The user-facing half of the vectors above: the refinement has to reach the
  # reported ICD-10 code, not just the detail.
  depth_of <- function(severity) {
    chart <- odontogram_chart(list(
      version = "2.22", globals = list(),
      teeth = list(`26` = list(caries = list("caries-occlusal"), cariesSeverity = list(occlusal = severity)))
    ))
    odontogram_diagnoses(chart)$icd10
  }
  expect_identical(depth_of(2), "K02.0")
  expect_identical(depth_of(5), "K02.1")

  no_evidence <- odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`26` = list(caries = list("caries-occlusal")))
  ))
  expect_identical(odontogram_diagnoses(no_evidence)$icd10, "K02")
})

test_that("a filled surface's severity score is not read as a depth", {
  # The one invisible predicate. On a filled surface `cariesSeverity` is a CARS
  # activity score, not an ICDAS depth, so the code stays at the unrefined K02 --
  # reading it would claim "caries of dentine" from a number that never spoke
  # about depth. A radiograph is read either way.
  filled <- list(
    caries = list("caries-occlusal"), cariesSeverity = list(occlusal = 5),
    fillingSurfaces = list("occlusal"), fillingMaterial = "composite",
    fillingSurfaceMaterials = list(occlusal = "composite")
  )
  chart <- odontogram_chart(list(version = "2.22", globals = list(), teeth = list(`26` = filled)))
  got <- odontogram_diagnoses(chart)
  expect_identical(got$icd10, "K02")
  expect_true(is.na(got$depth))

  filled$radiographicDepth <- list(occlusal = "D2")
  with_radiograph <- odontogram_chart(list(version = "2.22", globals = list(), teeth = list(`26` = filled)))
  expect_identical(odontogram_diagnoses(with_radiograph)$icd10, "K02.1")
})

test_that("an empty mouth derives nothing, as a typed frame", {
  chart <- odontogram_chart(list(version = "2.22", globals = list(), teeth = list()))
  got <- odontogram_diagnoses(chart)
  expect_identical(nrow(got), 0L)
  expect_identical(
    names(got),
    c("tooth", "key", "icd10", "display", "depth", "surface")
  )
  expect_true(is.character(got$tooth))
})

test_that("the goldens' own charts derive what the engine coded in their bundles", {
  # The strongest check available short of the writer itself: the engine put
  # Conditions in the published bundles, and the same charts must derive the
  # same ICD-10 codes on the same teeth here.
  for (case in spec_json("conformance/fhir-golden.json")) {
    chart <- suppressWarnings(odontogram_chart(case$payload, validate = "none"))
    got <- odontogram_diagnoses(chart)
    got <- got[!is.na(got$icd10), , drop = FALSE]

    conditions <- Filter(
      function(e) identical(json_scalar_chr(e$resource$resourceType), "Condition") &&
        !identical(json_scalar_chr(e$resource$id), "odontogram-perio-condition"),
      case$bundle$entry
    )
    engine <- vapply(conditions, function(e) {
      paste(
        coding_code(e$resource$bodySite, "urn:iso:std:iso:3950"),
        json_scalar_chr(e$resource$code$coding[[1L]]$code)
      )
    }, character(1L))

    # The engine renumbers a primary tooth on the body site; compare on the same
    # footing rather than loosening the assertion.
    ours <- paste(iso3950_from_fdi(got$tooth, chart$teeth), got$icd10)
    expect_setequal(ours, engine)
  }
})

test_that("a spec field that does not exist reads as absent, not as its neighbour", {
  # `$` on a list falls back to PARTIAL matching when there is no exact match,
  # so `entry$icd10` returns `icd10Display` on the two entries that have no
  # ICD-10 code -- a wrong code reported with full confidence. Every access to
  # externally-supplied data in this package is exact for that reason, and this
  # is the regression test for it: the two uncoded keys are the live case.
  spec <- spec_json("dx-diagnoses.json")$codes
  for (key in c("periImplantMucositis", "periImplantitis")) {
    expect_null(spec[[key]][["icd10"]], info = key)
    expect_identical(spec[[key]]$icd10, spec[[key]][["icd10Display"]], info = key)
  }
})

test_that("a severity score without a charted surface does not invent caries", {
  # The same partial-matching trap on a tooth record: `record$caries` returns
  # `cariesSeverity` on a record that has a score but no charted surface, which
  # would derive caries from nothing. The engine derives none here.
  chart <- odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`26` = list(cariesSeverity = list(occlusal = 5)))
  ))
  expect_identical(nrow(odontogram_diagnoses(chart)), 0L)
})
