record <- function() read_odontogram(system.file(
  "extdata", "periodontal-record.json", package = "odontogram"
))

bundle_of <- function(...) {
  jsonlite::fromJSON(write_fhir(...), simplifyVector = FALSE)
}

observations <- function(bundle) {
  Filter(function(e) identical(e$resource$resourceType, "Observation"),
         bundle$entry)
}

DDE_PROFILE <- paste0(
  "http://hl7.org/fhir/us/dental-data-exchange/StructureDefinition/",
  "dental-findings"
)
DDE_SYSTEM <- "http://hl7.org/fhir/us/dental-data-exchange/CodeSystem/dental-category"

test_that("plain FHIR claims conformance to no implementation guide", {
  bundle <- bundle_of(record())
  for (entry in observations(bundle)) {
    expect_null(entry$resource$meta$profile)
    expect_length(entry$resource$category, 1L)
  }
})

test_that("the asserted profile is the IG's own canonical URL, literally", {
  # Pinned as a literal so a typo in the URL fails here rather than being
  # discovered by someone else's validator.
  bundle <- bundle_of(record(), profile = "dental-data-exchange")
  profiled <- observations(bundle)
  expect_gt(length(profiled), 0L)
  for (entry in profiled) {
    expect_identical(
      unlist(entry$resource$meta$profile, use.names = FALSE), DDE_PROFILE
    )
  }
})

test_that("the profile's category is added, and the exam category kept", {
  bundle <- bundle_of(record(), profile = "dental-data-exchange")
  for (entry in observations(bundle)) {
    categories <- entry$resource$category
    expect_length(categories, 2L)
    systems <- vapply(categories, function(c) c$coding[[1L]]$system,
                      character(1))
    expect_identical(
      systems,
      c("http://terminology.hl7.org/CodeSystem/observation-category",
        DDE_SYSTEM)
    )
    dental <- categories[[2L]]$coding[[1L]]
    expect_identical(dental$code, "dental")
    expect_identical(dental$display, "Dental")
  }
})

test_that("nothing but an Observation is profiled", {
  # The IG names profiles for Condition and ServiceRequest too, but their
  # canonical URLs were not read from it, so they must not be asserted.
  bundle <- bundle_of(record(), profile = "dental-data-exchange")
  others <- Filter(
    function(e) !identical(e$resource$resourceType, "Observation"),
    bundle$entry
  )
  expect_gt(length(others), 0L)
  for (entry in others) {
    expect_null(entry$resource$meta$profile)
  }
  expect_true("Condition" %in% vapply(
    others, function(e) e$resource$resourceType, character(1)
  ))
})

test_that("asserting the profile does not change what the bundle means", {
  chart <- record()
  plain <- tempfile(fileext = ".json")
  profiled <- tempfile(fileext = ".json")
  write_fhir(chart, plain)
  write_fhir(chart, profiled, profile = "dental-data-exchange")
  from_plain <- read_fhir(plain)
  from_profiled <- read_fhir(profiled)
  expect_identical(from_profiled$teeth, from_plain$teeth)
  expect_identical(from_profiled$globals, from_plain$globals)
})

test_that("the profile is asserted once however often it is applied", {
  entry <- list(resource = list(
    resourceType = "Observation",
    meta = list(profile = list(DDE_PROFILE)),
    category = list()
  ))
  once <- fhir_assert_dental_profile(list(entry))
  expect_identical(
    unlist(once[[1L]]$resource$meta$profile, use.names = FALSE), DDE_PROFILE
  )
  expect_length(once[[1L]]$resource$meta$profile, 1L)
})

test_that("a profile already on a resource is kept beside the new one", {
  other <- "http://example.org/StructureDefinition/something-else"
  entry <- list(resource = list(
    resourceType = "Observation",
    meta = list(profile = list(other)),
    category = list()
  ))
  result <- fhir_assert_dental_profile(list(entry))
  expect_identical(
    unlist(result[[1L]]$resource$meta$profile, use.names = FALSE),
    c(other, DDE_PROFILE)
  )
})

test_that("write_fhir() refuses an implementation guide it does not know", {
  expect_error(write_fhir(record(), profile = "us-core"))
  expect_error(write_fhir(record(), profile = TRUE))
})
