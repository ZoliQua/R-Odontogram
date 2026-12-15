# A tiny valid document, used as the base that each test breaks in one way.
minimal_chart <- function(...) {
  utils::modifyList(
    list(version = "2.22", globals = list(), teeth = list()),
    list(...)
  )
}

test_that("the validator implements every keyword the vendored schema uses", {
  # This is the test that makes a hand-written subset validator safe. A
  # validator that silently ignores a keyword reports a document as valid when
  # it is not, and nothing else here would notice. If re-vendoring a newer spec
  # release introduces `oneOf`, `allOf`, `if`/`then`, `$dynamicRef` or anything
  # else outside the subset, this fails and names it.
  used <- schema_keywords(spec_json("payload.schema.json"))
  unimplemented <- setdiff(used, c(.schema_assertions, .schema_annotations))
  expect_identical(unimplemented, character())
})

test_that("the engine's own goldens validate, except the one documented defect", {
  # The strongest available check that the validator neither misses real
  # violations nor invents false ones: four documents the engine itself wrote,
  # against the schema the engine itself generated. The only disagreement is
  # the non-FDI tooth key `"50"` that the bundle README documents as a fixture
  # generator defect -- a key a conformant reader must ignore rather than
  # reject. Finding exactly that and nothing else is the point.
  goldens <- jsonlite::fromJSON(
    spec_file("conformance/roundtrip-golden.json"),
    simplifyVector = FALSE
  )
  problems <- lapply(goldens, function(case) validate_payload(case$parsed))
  names(problems) <- vapply(goldens, function(case) case$name, character(1))

  expect_identical(
    unlist(problems, use.names = FALSE),
    "/teeth: \"50\" is not a permitted key (keys must match /^[1-4][1-8]$/)"
  )
  expect_identical(names(which(lengths(problems) > 0L)), "mixed")
})

test_that("JSON types survive the parse and are told apart", {
  parse <- function(text) jsonlite::fromJSON(text, simplifyVector = FALSE)
  expect_identical(json_type(parse("{}")), "object")
  # An empty array is the one value R cannot spell distinctly: `list()` is both
  # `[]` and what anyone writes by hand for `{}`. It is reported as neither and
  # accepted as either, and the schema decides which assertions apply to it.
  expect_identical(json_type(parse("[]")), "empty")
  expect_true(json_type_matches(list(), "array"))
  expect_true(json_type_matches(list(), "object"))
  expect_false(json_type_matches(list(), "string"))
  expect_identical(json_type(parse('{"a":1}')), "object")
  expect_identical(json_type(parse("[1]")), "array")
  expect_identical(json_type(parse('"x"')), "string")
  expect_identical(json_type(parse("true")), "boolean")
  expect_identical(json_type(parse("null")), "null")
  # JSON Schema's `integer` is a property of the value, not of the storage.
  expect_identical(json_type(parse("2")), "integer")
  expect_identical(json_type(parse("2.0")), "integer")
  expect_identical(json_type(parse("2.5")), "number")
  expect_true(json_type_matches(2L, "number"))
  expect_false(json_type_matches(2.5, "integer"))
})

test_that("a missing required key is reported at the document root", {
  expect_identical(
    validate_payload(list(version = "2.22", globals = list())),
    "the document: missing required teeth"
  )
})

test_that("an undeclared field and an undeclared value are both refused", {
  expect_match(
    validate_payload(minimal_chart(teeth = list(`16` = list(mobility = "m9")))),
    "^/teeth/16/mobility: \"m9\" is not one of none, m1, m2, m3$"
  )
  expect_match(
    validate_payload(minimal_chart(teeth = list(`16` = list(mobilty = "m1")))),
    "^/teeth/16: mobilty is not permitted here$"
  )
})

test_that("a tooth key outside the FDI range is refused by name", {
  expect_match(
    validate_payload(minimal_chart(teeth = list(`99` = list()))),
    "\"99\" is not a permitted key",
    fixed = TRUE
  )
  expect_identical(validate_payload(minimal_chart(teeth = list(`18` = list()))), character())
})

# A periodontal record is required to carry all four maps, so a fixture that
# charts one site still has to be shaped like a real one.
perio_chart <- function(pd = list(MB = 5L), gm = list(MB = 0L), bop = list(), sup = list()) {
  minimal_chart(teeth = list(`16` = list(
    perio = list(pd = pd, gm = gm, bop = bop, sup = sup)
  )))
}

test_that("a periodontal record has to carry the depths, and nothing else", {
  # `pd` is what makes a site charted, so a record without it says nothing and is
  # refused. The other three are omit-when-empty: the engine's serializer writes
  # all four together, but its FHIR importer emits only the parts the bundle
  # expressed, and both are chart documents.
  #
  # This test asserted the opposite -- that all four were required -- because
  # the published schema said so. Adding a periodontal conformance fixture to
  # the engine showed that the engine's own round-trip output failed its own
  # published schema, and the requirement was corrected upstream to `pd` alone.
  # The wrong version of this test had encoded that defect as truth.
  expect_identical(
    validate_payload(minimal_chart(teeth = list(`16` = list(perio = list(pd = list(MB = 5L)))))),
    character()
  )
  expect_identical(
    validate_payload(minimal_chart(teeth = list(`16` = list(perio = list(gm = list(MB = 1L)))))),
    "/teeth/16/perio: missing required pd"
  )
  expect_identical(validate_payload(perio_chart()), character())
})

test_that("a probing depth outside the probe's range is refused", {
  expect_identical(validate_payload(perio_chart(pd = list(MB = 5L))), character())
  expect_match(validate_payload(perio_chart(pd = list(MB = 0L))), "below the minimum of 1", fixed = TRUE)
  expect_match(validate_payload(perio_chart(pd = list(MB = 16L))), "above the maximum of 15", fixed = TRUE)
  # Recession is signed: a negative gingival margin is normal, a negative
  # probing depth is not.
  expect_identical(validate_payload(perio_chart(gm = list(MB = -3L))), character())
})

test_that("a bleeding site has to be a site code", {
  expect_identical(validate_payload(perio_chart(bop = list("MB", "DB"))), character())
  expect_match(validate_payload(perio_chart(bop = list("mb"))), "is not one of MB, B, DB", fixed = TRUE)
})

test_that("a non-integer reading is refused where the schema asks for one", {
  expect_match(
    validate_payload(perio_chart(pd = list(MB = 3.5))),
    "expected integer, got number",
    fixed = TRUE
  )
})

test_that("a repeated set member is refused", {
  expect_match(
    validate_payload(minimal_chart(
      teeth = list(`16` = list(caries = list("caries-buccal", "caries-buccal")))
    )),
    "repeated items (\"caries-buccal\")",
    fixed = TRUE
  )
})

test_that("a set given as a bare string is refused rather than coerced", {
  expect_match(
    validate_payload(minimal_chart(teeth = list(`16` = list(caries = "caries-buccal")))),
    "expected array, got string",
    fixed = TRUE
  )
})

test_that("the version string has to look like a version", {
  expect_match(
    validate_payload(minimal_chart(version = "2.22.1")),
    "does not match",
    fixed = TRUE
  )
  expect_match(validate_payload(minimal_chart(version = 2.22)), "expected string, got number")
  # Any 2.x validates: the schema deliberately does not pin the version, because
  # the engine imports every version from 1.4 up.
  expect_identical(validate_payload(minimal_chart(version = "1.4")), character())
})

test_that("a date and a name are checked the way the schema asks", {
  expect_match(
    validate_payload(minimal_chart(case = list(examDate = "14/12/2026"))),
    "/case/examDate",
    fixed = TRUE
  )
  expect_match(validate_payload(minimal_chart(case = list(patientName = ""))), "shorter than 1")
  expect_identical(
    validate_payload(minimal_chart(case = list(examDate = "2026-12-14", patientName = "A"))),
    character()
  )
})

test_that("multipleOf survives binary floating point", {
  # 7.3 / 0.1 is 72.99999999999999 in binary floating point. A modulo test
  # would reject a perfectly ordinary HbA1c reading; the comparison has to be
  # tolerant in the direction of the data.
  expect_identical(validate_payload(minimal_chart(case = list(hba1c = 7.3))), character())
  expect_identical(validate_payload(minimal_chart(case = list(hba1c = 5.8))), character())
  expect_match(validate_payload(minimal_chart(case = list(hba1c = 7.25))), "not a multiple of 0.1")
})

test_that("every problem is reported, not just the first", {
  problems <- validate_payload(list(
    version = "nope",
    globals = list(),
    teeth = list(
      `16` = list(mobility = "m9"),
      `99` = list(),
      `21` = list(perio = list(pd = list(MB = 99L), gm = list(MB = 0L), bop = list(), sup = list()))
    )
  ))
  expect_length(problems, 4L)
  expect_true(any(grepl("/version", problems, fixed = TRUE)))
  expect_true(any(grepl("/teeth/16/mobility", problems, fixed = TRUE)))
  expect_true(any(grepl("\"99\"", problems, fixed = TRUE)))
  expect_true(any(grepl("/teeth/21/perio/pd/MB", problems, fixed = TRUE)))
})

test_that("a wrong type is reported once, without cascading into its contents", {
  # `teeth` as an array cannot have its tooth records checked at all. Reporting
  # the type once is useful; reporting it plus a consequence per element is
  # noise that buries the real problem.
  problems <- validate_payload(list(
    version = "2.22", globals = list(),
    teeth = list(list(mobility = "m9"), list(mobility = "m8"))
  ))
  expect_identical(problems, "/teeth: expected object, got array")
})

test_that("the plan chart is held to the same contract as the status chart", {
  # `plan` and `teeth` are the same shape by `$ref`; a validator that resolved
  # the reference wrongly would check one and wave the other through.
  expect_match(
    validate_payload(minimal_chart(plan = list(`16` = list(mobility = "m9")))),
    "^/plan/16/mobility: \"m9\" is not one of",
  )
})

test_that("customStates is the one open object, and stays open", {
  # The engine neither defines nor validates plugin state. If a future release
  # closed it, charts carrying host plugin data would start failing validation
  # here, which is a contract change worth noticing.
  expect_identical(
    validate_payload(minimal_chart(
      teeth = list(`16` = list(customStates = list(somePlugin = list(whatever = 1L))))
    )),
    character()
  )
})

test_that("a document parsed with simplifyVector fails loudly, not quietly", {
  # Simplification destroys the JSON types the schema constrains: a one-element
  # array becomes a scalar and a longer one becomes a vector. The documented
  # requirement is `simplifyVector = FALSE`; this records that ignoring it
  # produces complaints rather than a false clean bill of health.
  text <- '{"version":"2.22","globals":{},"teeth":{"16":{"caries":["caries-buccal"]}}}'
  expect_identical(
    validate_payload(jsonlite::fromJSON(text, simplifyVector = FALSE)),
    character()
  )
  expect_gt(length(validate_payload(jsonlite::fromJSON(text, simplifyVector = TRUE))), 0L)
})

test_that("validate_payload refuses something that is not a document", {
  expect_error(validate_payload("{}"), "must be a parsed chart document")
  expect_error(validate_payload(42), "not a numeric")
})
