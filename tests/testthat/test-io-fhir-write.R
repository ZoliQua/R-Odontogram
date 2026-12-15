# Writing a bundle: the conformance test for `write_fhir()`.
#
# Seven bundles the engine itself exported, each published beside the payload it
# was built from. Reading that payload and writing it back must produce the same
# bundle -- resource for resource, component for component, value for value.
# That pairing is the whole reason the goldens carry their input: without it a
# fixture can only hold a READER to account.
#
# Object KEY order is normalised away and array order is not. A JSON object's
# key order carries no meaning -- `{"a":1,"b":2}` and `{"b":2,"a":1}` are the
# same object, and the engine's order is an artefact of the order its statements
# run in -- while an array's order is data: the components of a periodontal panel
# are a sequence, and so are the entries of a bundle.

sort_keys <- function(x) {
  if (is.list(x)) {
    x <- lapply(x, sort_keys)
    if (!is.null(names(x))) x <- x[order(names(x))]
  }
  x
}

write_and_parse <- function(chart, ...) {
  jsonlite::fromJSON(write_fhir(chart, ...), simplifyVector = FALSE)
}

golden_bundles <- function() spec_json("conformance/fhir-golden.json")

#' The tooth an entry's body site names, whichever shape it takes
#'
#' `Observation.bodySite` is a single concept and `Condition.bodySite` and
#' `ServiceRequest.bodySite` are arrays of them -- FHIR declares them that way,
#' and the engine follows FHIR.
#' @noRd
entry_tooth <- function(entry) {
  site <- entry$resource$bodySite
  if (is.null(names(site)) && length(site) > 0L) site <- site[[1L]]
  json_scalar_chr(site$coding[[1L]]$code)
}

#' The golden bundle minus the resources about teeth a reader must ignore
#'
#' The one documented difference between what the engine writes and what this
#' package can write back. A payload may carry keys that are not FDI permanent
#' teeth -- the `mixed` fixture carries eight, and the specification requires a
#' reader to IGNORE them rather than reject the document, so they are not in the
#' chart and nothing about them can be written. The engine's exporter writes
#' whatever is in the payload, so its bundle has them.
#'
#' Removing exactly those entries, and asserting which keys they came from,
#' states the difference instead of tolerating it.
#' @noRd
golden_without_dropped <- function(bundle, dropped) {
  if (length(dropped) == 0L) {
    return(bundle)
  }
  bundle$entry <- Filter(function(e) !(entry_tooth(e) %in% dropped), bundle$entry)
  bundle
}

test_that("every golden bundle is rebuilt from the payload it was built from", {
  for (case in golden_bundles()) {
    chart <- suppressWarnings(odontogram_chart(case$payload, validate = "none"))
    expect_equal(
      sort_keys(write_and_parse(chart)),
      sort_keys(golden_without_dropped(case$bundle, chart_dropped(chart))),
      info = json_scalar_chr(case$name)
    )
  }
})

test_that("the one difference from the engine's own bundles is the keys a reader must ignore", {
  # Named, counted and located, so it can never quietly grow into something
  # else. Six of the seven fixtures match the engine's bundle entry for entry.
  differing <- list()
  for (case in golden_bundles()) {
    chart <- suppressWarnings(odontogram_chart(case$payload, validate = "none"))
    dropped <- chart_dropped(chart)
    if (length(dropped) == 0L) next
    removed <- Filter(function(e) entry_tooth(e) %in% dropped, case$bundle$entry)
    differing[[json_scalar_chr(case$name)]] <- list(dropped = dropped, removed = removed)
  }
  expect_named(differing, "mixed")
  expect_identical(
    differing$mixed$dropped,
    c("19", "20", "29", "30", "39", "40", "49", "50")
  )
  # Eight keys, but only ONE of them carries a finding the exporter wrote at all.
  expect_length(differing$mixed$removed, 1L)
  expect_identical(
    json_scalar_chr(differing$mixed$removed[[1L]]$resource$id),
    "odontogram-observation-50-periapical-lesion-type"
  )
})

test_that("the rebuilt bundles carry the same resources under the same URLs", {
  # Stated separately from the comparison above, because it is the claim a
  # receiving system actually relies on: every resource is addressable at the
  # URL the engine gave it, and no resource appeared or went missing.
  for (case in golden_bundles()) {
    chart <- suppressWarnings(odontogram_chart(case$payload, validate = "none"))
    got <- write_and_parse(chart)
    want <- golden_without_dropped(case$bundle, chart_dropped(chart))
    expect_identical(
      vapply(got$entry, function(e) json_scalar_chr(e$fullUrl), character(1L)),
      vapply(want$entry, function(e) json_scalar_chr(e$fullUrl), character(1L)),
      info = json_scalar_chr(case$name)
    )
  }
})

test_that("a chart read from a bundle writes that bundle back", {
  # The round trip in the other direction, and a weaker claim on purpose: the
  # reader is lossy in places the specification names -- suppuration, three of
  # the case fields, the plan chart -- so this holds only for what survives
  # reading. The published round-trip golden is what says where that is.
  payloads <- spec_json("conformance/roundtrip-golden.json")
  for (i in seq_along(payloads)) {
    parsed <- payloads[[i]]$parsed
    chart <- suppressWarnings(odontogram_chart(parsed, validate = "none"))
    first <- write_and_parse(chart)
    again <- suppressWarnings(odontogram_chart(
      fhir_to_payload(first)$document,
      validate = "none"
    ))
    expect_equal(
      sort_keys(write_and_parse(again)),
      sort_keys(first),
      info = json_scalar_chr(payloads[[i]]$name)
    )
  }
})

test_that("writing is deterministic", {
  chart <- suppressWarnings(odontogram_chart(golden_bundles()[[3L]]$payload, validate = "none"))
  expect_identical(write_fhir(chart), write_fhir(chart))
})

test_that("a file is written as bytes and reads back identically", {
  chart <- suppressWarnings(odontogram_chart(golden_bundles()[[3L]]$payload, validate = "none"))
  path <- withr::local_tempfile(fileext = ".json")
  expect_identical(write_fhir(chart, path), path)
  expect_equal(
    jsonlite::fromJSON(path, simplifyVector = FALSE),
    jsonlite::fromJSON(write_fhir(chart), simplifyVector = FALSE)
  )
})

test_that("pretty printing changes the whitespace and nothing else", {
  chart <- suppressWarnings(odontogram_chart(golden_bundles()[[4L]]$payload, validate = "none"))
  compact <- write_fhir(chart)
  indented <- write_fhir(chart, pretty = TRUE)
  expect_false(identical(compact, indented))
  expect_equal(
    jsonlite::fromJSON(indented, simplifyVector = FALSE),
    jsonlite::fromJSON(compact, simplifyVector = FALSE)
  )
})

# ---- The decisions a golden comparison alone would not explain -------------

test_that("a supplied subject replaces the placeholder and removes the Patient", {
  # A chart has no patient: it is a mouth. The placeholder says so out loud
  # rather than leaving the subject dangling, and naming a real patient makes it
  # unnecessary -- emitting it anyway would put a second, fictional patient in a
  # bundle that is about a real one.
  chart <- suppressWarnings(odontogram_chart(golden_bundles()[[3L]]$payload, validate = "none"))
  got <- write_and_parse(chart, subject = "Patient/123")

  types <- vapply(got$entry, function(e) json_scalar_chr(e$resource$resourceType), character(1L))
  expect_false("Patient" %in% types)
  # The CodeSystem is a terminology resource and has no subject at all, so it is
  # not part of this claim.
  subjects <- unlist(lapply(got$entry, function(e) {
    json_scalar_chr(e$resource$subject$reference)
  }))
  expect_identical(unique(subjects[!is.na(subjects)]), "Patient/123")

  default <- write_and_parse(chart)
  expect_identical(
    json_scalar_chr(default$entry[[1L]]$resource$resourceType), "Patient"
  )
})

test_that("an empty or non-string subject is refused rather than guessed at", {
  chart <- suppressWarnings(odontogram_chart(golden_bundles()[[1L]]$payload, validate = "none"))
  expect_error(write_fhir(chart, subject = ""), "non-empty")
  expect_error(write_fhir(chart, subject = 42), "non-empty")
  expect_error(write_fhir(chart, subject = c("a", "b")), "non-empty")
})

test_that("the CodeSystem is the vendored one verbatim, under its canonical URL", {
  # Its canonical URL is its identity, so that is its entry URL -- a
  # `/CodeSystem/<id>` URL would claim a second identity for the same resource.
  chart <- suppressWarnings(odontogram_chart(golden_bundles()[[1L]]$payload, validate = "none"))
  got <- write_and_parse(chart)
  entry <- Filter(
    function(e) identical(json_scalar_chr(e$resource$resourceType), "CodeSystem"),
    got$entry
  )
  expect_length(entry, 1L)
  vendored <- spec_json("terminology/CodeSystem-odontogram.json")
  expect_equal(entry[[1L]]$resource, vendored)
  expect_identical(json_scalar_chr(entry[[1L]]$fullUrl), json_scalar_chr(vendored$url))

  # It sits after the Patient rather than at the end, so the code system a
  # reader needs is near the front instead of behind every finding in the mouth.
  expect_identical(json_scalar_chr(got$entry[[1L]]$resource$resourceType), "Patient")
  expect_identical(json_scalar_chr(got$entry[[2L]]$resource$resourceType), "CodeSystem")

  without <- write_and_parse(chart, code_system = FALSE)
  types <- vapply(without$entry, function(e) json_scalar_chr(e$resource$resourceType), character(1L))
  expect_false("CodeSystem" %in% types)
})

test_that("a primary tooth leaves under its own ISO 3950 number", {
  # The payload keys every tooth under its permanent slot, including one charted
  # as primary. Outside the chart the number means what it says, so tooth 14
  # charted as a milk tooth is body site 54 -- and a primary MOLAR slot has no
  # equivalent, so positions 6 to 8 keep their permanent number.
  expect_identical(iso3950_from_fdi("14", list(toothSelection = "milktooth")), "54")
  expect_identical(iso3950_from_fdi("16", list(toothSelection = "milktooth")), "16")
  expect_identical(iso3950_from_fdi("14", list(toothSelection = "tooth-base")), "14")

  chart <- suppressWarnings(odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`14` = list(toothSelection = "milktooth"))
  ), validate = "none"))
  got <- write_and_parse(chart)
  sites <- unlist(lapply(got$entry, function(e) {
    json_scalar_chr(e$resource$bodySite$coding[[1L]]$code)
  }))
  expect_identical(unique(sites[!is.na(sites)]), "54")
})

test_that("an uncoded diagnosis emits no Condition at all", {
  # Peri-implantitis is a real diagnosis that ICD-10 has no code for. It is
  # derived and reported by odontogram_diagnoses(), and there is nothing to
  # build a Condition's code from, so none is written.
  chart <- suppressWarnings(odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`46` = list(toothSelection = "implant", periImplant = "peri-implantitis-mild"))
  ), validate = "none"))
  expect_identical(odontogram_diagnoses(chart)$key, "periImplantitis")

  got <- write_and_parse(chart)
  types <- vapply(got$entry, function(e) json_scalar_chr(e$resource$resourceType), character(1L))
  expect_false("Condition" %in% types)
})

test_that("a laterality rides on a case Condition only where the catalog allows one", {
  # "Left bruxism" is not a finding. A side authored on a key the catalog marks
  # as not lateralizable is dropped rather than carried.
  chart <- suppressWarnings(odontogram_chart(list(
    version = "2.22", globals = list(),
    case = list(caseConditions = list(tmjDisorder = "left", bruxism = "right"))
  ), validate = "none"))
  got <- write_and_parse(chart)
  conditions <- Filter(
    function(e) identical(json_scalar_chr(e$resource$resourceType), "Condition"),
    got$entry
  )
  by_id <- stats::setNames(conditions, vapply(conditions, function(e) {
    json_scalar_chr(e$resource$id)
  }, character(1L)))

  tmj <- by_id[["odontogram-case-tmjDisorder"]]$resource
  expect_identical(
    json_scalar_chr(tmj$bodySite[[1L]]$coding[[1L]]$code), "laterality:left"
  )
  expect_null(by_id[["odontogram-case-bruxism"]]$resource$bodySite)
})

test_that("a withdrawn intention asks for no service", {
  # A flag lowered in the plan, or a value cleared back to its default, is an
  # intention withdrawn. There is no service to request for it.
  plan_requests <- function(status, plan) {
    payload <- list(
      version = "2.22", globals = list(),
      teeth = list(`16` = status), plan = list(`16` = plan)
    )
    got <- write_and_parse(suppressWarnings(odontogram_chart(payload, validate = "none")))
    requests <- Filter(
      function(e) identical(json_scalar_chr(e$resource$resourceType), "ServiceRequest"),
      got$entry
    )
    vapply(requests, function(e) json_scalar_chr(e$resource$id), character(1L))
  }
  expect_identical(
    plan_requests(list(), list(crownNeeded = TRUE)),
    "odontogram-plan-crownNeeded-16"
  )
  expect_length(plan_requests(list(crownNeeded = TRUE), list()), 0L)
  expect_identical(
    plan_requests(list(), list(restorationType = "crown")),
    "odontogram-plan-restorationType-16"
  )
  expect_length(plan_requests(list(restorationType = "crown"), list(restorationType = "none")), 0L)
})

test_that("only an intervention becomes a service request", {
  # A planned pulp diagnosis is an expected OUTCOME of endodontic treatment, not
  # a service: a request asking for "pulp: normal" would be nonsense. Which axes
  # are interventions is read from the specification, never retyped.
  axes <- odontogram_axes()
  expect_false(any(axes$plan_service[axes$axis %in% c("pulpDx", "apicalDx", "mobility")]))
  expect_true(all(axes$plan_service[axes$axis %in% c("restorationType", "endo")]))

  payload <- list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list(pulpDx = "necrosis")),
    plan = list(`16` = list(pulpDx = "normal", endo = "endo-filling"))
  )
  got <- write_and_parse(suppressWarnings(odontogram_chart(payload, validate = "none")))
  requests <- Filter(
    function(e) identical(json_scalar_chr(e$resource$resourceType), "ServiceRequest"),
    got$entry
  )
  expect_identical(
    vapply(requests, function(e) json_scalar_chr(e$resource$id), character(1L)),
    "odontogram-plan-endo-16"
  )
  expect_identical(
    json_scalar_chr(requests[[1L]]$resource$note[[1L]]$text),
    "Endodontic status: none → Root canal filling"
  )
})

test_that("bleeding is explicit on every charted site and absent everywhere else", {
  # This is what %BOP turns on: "charted, did not bleed" has to stay
  # distinguishable from "nobody probed here".
  chart <- suppressWarnings(odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list(perio = list(pd = list(MB = 3, B = 4), bop = list("MB"))))
  ), validate = "none"))
  got <- write_and_parse(chart)
  panel <- Filter(function(e) {
    identical(json_scalar_chr(e$resource$code$coding[[1L]]$code), "74029-0")
  }, got$entry)[[1L]]$resource

  bop <- Filter(function(c) {
    identical(json_scalar_chr(c$code$coding[[1L]]$code), "perio-bop")
  }, panel$component)
  expect_length(bop, 2L)
  expect_identical(vapply(bop, function(c) json_scalar_lgl(c$valueBoolean), logical(1L)), c(TRUE, FALSE))
})

test_that("recession is emitted only where there is recession", {
  # A margin at or coronal to the CEJ has nothing to state under that LOINC
  # code. The attachment level still carries the pseudopocket, signed.
  panel_of <- function(gm) {
    chart <- suppressWarnings(odontogram_chart(list(
      version = "2.22", globals = list(),
      teeth = list(`16` = list(perio = list(pd = list(MB = 5), gm = list(MB = gm))))
    ), validate = "none"))
    got <- write_and_parse(chart)
    panel <- Filter(function(e) {
      identical(json_scalar_chr(e$resource$code$coding[[1L]]$code), "74029-0")
    }, got$entry)[[1L]]$resource
    vapply(panel$component, function(c) json_scalar_chr(c$code$coding[[1L]]$code), character(1L))
  }
  expect_identical(panel_of(2), c("32910-2", "32911-0", "32912-8", "perio-bop"))
  expect_identical(panel_of(-2), c("32910-2", "32912-8", "perio-bop"))
})

test_that("the risk factors are written for a healthy patient too", {
  # They are charted facts about the patient, not an artefact of having a
  # diagnosis. Gated behind the Condition they were dropped for every healthy
  # case, and the case block came back from a round trip empty.
  chart <- suppressWarnings(odontogram_chart(list(
    version = "2.22", globals = list(),
    case = list(smokingStatus = "current", cigarettesPerDay = 15, hba1c = 8.2, diabetesStatus = "present")
  ), validate = "none"))
  expect_identical(perio_classification(chart)$diagnosis, "health")

  got <- write_and_parse(chart)
  ids <- unlist(lapply(got$entry, function(e) json_scalar_chr(e$resource$id)))
  expect_true(all(c(
    "odontogram-perio-smoking-observation",
    "odontogram-perio-hba1c-observation",
    "odontogram-perio-diabetes-observation"
  ) %in% ids))
  types <- vapply(got$entry, function(e) json_scalar_chr(e$resource$resourceType), character(1L))
  expect_false("Condition" %in% types)
})

test_that("a periodontitis case carries its stage, grade and extent", {
  chart <- suppressWarnings(odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(
      `16` = list(perio = list(pd = list(MB = 7))),
      `26` = list(perio = list(pd = list(MB = 7)))
    ),
    case = list(smokingStatus = "current", cigarettesPerDay = 20)
  ), validate = "none"))
  final <- perio_classification(chart)
  expect_identical(final$diagnosis, "periodontitis")

  got <- write_and_parse(chart)
  condition <- Filter(function(e) {
    identical(json_scalar_chr(e$resource$id), "odontogram-perio-condition")
  }, got$entry)[[1L]]$resource

  expect_identical(json_scalar_chr(condition$code$coding[[1L]]$code), "K05.3")
  expect_identical(
    json_scalar_chr(condition$code$coding[[2L]]$code), "periodontal-diagnosis:periodontitis"
  )
  expect_identical(
    vapply(condition$stage, function(s) json_scalar_chr(s$summary$coding[[1L]]$code), character(1L)),
    c(paste0("stage-", final$stage), paste0("grade-", final$grade), paste0("extent-", final$extent))
  )
  # The evidence references the smoking Observation that is in the same bundle.
  expect_identical(
    json_scalar_chr(condition$evidence[[1L]]$detail[[1L]]$reference),
    fhir_full_url("Observation", "odontogram-perio-smoking-observation")
  )
})

test_that("an empty chart is a valid bundle with nothing clinical in it", {
  chart <- odontogram_chart(list(version = "2.22", globals = list(), teeth = list()))
  got <- write_and_parse(chart)
  expect_identical(json_scalar_chr(got$resourceType), "Bundle")
  expect_identical(json_scalar_chr(got$type), "collection")
  expect_identical(
    vapply(got$entry, function(e) json_scalar_chr(e$resource$resourceType), character(1L)),
    c("Patient", "CodeSystem")
  )
})

test_that("the caries severity names the scale it is on", {
  # No golden bundle has a surface that is both carious and filled, so nothing
  # above covers this -- and it is the sharpest claim a caries component makes.
  # The SAME 0-6 number is an ICDAS depth on an unfilled surface and a CARS
  # activity grade on a filled one. They are different scales, published under
  # different systems, and a reader that takes one for the other reads a lesion's
  # activity as its depth. The filling's presence is what tells them apart --
  # there is no second code saying which.
  component_of <- function(record) {
    chart <- suppressWarnings(odontogram_chart(list(
      version = "2.22", globals = list(), teeth = list(`26` = record)
    ), validate = "none"))
    got <- write_and_parse(chart)
    caries <- Filter(function(e) {
      identical(json_scalar_chr(e$resource$code$coding[[1L]]$code), "caries")
    }, got$entry)
    expect_length(caries, 1L)
    caries[[1L]]$resource$component[[1L]]$code$coding
  }

  primary <- component_of(list(
    caries = list("caries-occlusal"), cariesSeverity = list(occlusal = 4)
  ))
  expect_length(primary, 2L)
  expect_identical(json_scalar_chr(primary[[2L]]$system), "https://www.icdas.org")
  expect_identical(json_scalar_chr(primary[[2L]]$code), "ICDAS-4")
  expect_identical(
    json_scalar_chr(primary[[2L]]$display),
    "ICDAS 4 — Underlying dark shadow from dentine"
  )

  recurrent <- component_of(list(
    caries = list("caries-occlusal"), cariesSeverity = list(occlusal = 4),
    fillingSurfaces = list("occlusal"), fillingMaterial = "composite",
    fillingSurfaceMaterials = list(occlusal = "composite")
  ))
  expect_length(recurrent, 2L)
  expect_identical(
    json_scalar_chr(recurrent[[2L]]$system),
    spec_json("axes.json")[["localSystem"]]
  )
  expect_identical(json_scalar_chr(recurrent[[2L]]$code), "cars-4")
  expect_identical(json_scalar_chr(recurrent[[2L]]$display), "CARS score 4")

  # A surface with no score at all is presence, not a zero: zero is a real ICDAS
  # value meaning a sound surface, and claiming it of an uncharted surface would
  # assert an examination nobody made.
  unscored <- component_of(list(caries = list("caries-occlusal")))
  expect_length(unscored, 1L)
})

test_that("every local display written is the CodeSystem's own", {
  # The displays are read from the vendored CodeSystem rather than retyped, and
  # this is what says so: every engine-local coding in a bundle this package
  # writes must carry the display that code system publishes for it. The one
  # exception is a host plugin's custom state, whose code is built from a plugin
  # id the engine has never seen.
  concepts <- spec_json("terminology/CodeSystem-odontogram.json")[["concept"]]
  published <- stats::setNames(
    vapply(concepts, function(c) json_scalar_chr(c[["display"]]), character(1L)),
    vapply(concepts, function(c) json_scalar_chr(c[["code"]]), character(1L))
  )
  local_system <- spec_json("axes.json")[["localSystem"]]

  codings <- function(x) {
    if (!is.list(x)) {
      return(list())
    }
    found <- list()
    if (identical(json_scalar_chr(x$system), local_system)) found <- list(x)
    c(found, unlist(lapply(x, codings), recursive = FALSE))
  }

  checked <- 0L
  for (case in golden_bundles()) {
    chart <- suppressWarnings(odontogram_chart(case$payload, validate = "none"))
    for (coding in codings(write_and_parse(chart))) {
      code <- json_scalar_chr(coding$code)
      if (!(code %in% names(published))) next
      expect_identical(json_scalar_chr(coding$display), unname(published[[code]]), info = code)
      checked <- checked + 1L
    }
  }
  expect_gt(checked, 100L)
})
