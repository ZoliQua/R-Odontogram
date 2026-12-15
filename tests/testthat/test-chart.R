test_that("the FDI tooth list is the 32 permanent teeth in chart order", {
  teeth <- fdi_teeth()
  expect_length(teeth, 32L)
  expect_identical(teeth[1:3], c("18", "17", "16"))
  expect_identical(teeth[c(9L, 17L, 32L)], c("21", "38", "48"))
  expect_false(anyDuplicated(teeth) > 0L)
  # Exactly the keys the schema permits, and no primary numbering: a primary
  # tooth is charted in its successor's slot, not under 51-85.
  pattern <- spec_json("payload.schema.json")$properties$teeth$propertyNames$pattern
  expect_true(all(grepl(pattern, teeth)))
  expect_length(grep("^[5-8]", teeth), 0L)
})

test_that("a chart keeps the document it was given", {
  document <- list(
    version = "2.22",
    globals = list(wisdomVisible = TRUE),
    teeth = list(`16` = list(mobility = "m1", caries = list("caries-occlusal")))
  )
  chart <- odontogram_chart(document)

  expect_s3_class(chart, "odontogram_chart")
  expect_true(is_odontogram_chart(chart))
  expect_identical(chart$version, "2.22")
  expect_identical(chart$globals, document$globals)
  expect_identical(chart$teeth, document$teeth)
  expect_null(chart$case)
  expect_null(chart$plan)
  expect_identical(chart_problems(chart), character())
  expect_identical(chart_dropped(chart), character())
})

test_that("teeth are stored in the engine's own key order, whatever order they arrived in", {
  # Ascending numeric, because the engine's charts are JavaScript objects keyed
  # by tooth number and an integer-like object key iterates in ascending numeric
  # order whatever order it was inserted in. Applying it once on the way in is
  # what lets both writers reproduce the engine's output, and a document read
  # and written back come out the same.
  chart <- odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`36` = list(), `11` = list(), `18` = list())
  ))
  expect_identical(names(chart$teeth), c("11", "18", "36"))

  # Anatomical order is a PRESENTATION concern and stays one: `tooth` is a
  # factor whose levels are the canonical arch order, so ordering a frame by it
  # sorts anatomically whatever order the document used.
  # Anatomical order is a separate, PRESENTATIONAL thing: `tooth` is a factor
  # whose levels run along the arch, so ordering a frame by it sorts
  # anatomically -- which is a different sequence from the key order above.
  table <- odontogram_table(chart, "tooth", complete = FALSE)
  expect_identical(levels(table$tooth), fdi_teeth())
  expect_identical(as.character(sort(table$tooth)), c("18", "11", "36"))
})

test_that("a non-FDI tooth key is dropped, and said to have been dropped", {
  # The specification requires a reader to ignore these rather than reject the
  # document. Removing data without recording it is how a producer defect stays
  # invisible, so the key is kept on the object.
  chart <- suppressWarnings(odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list(mobility = "m1"), `50` = list(periapicalType = "granuloma"))
  )))
  expect_identical(names(chart$teeth), "16")
  expect_identical(chart_dropped(chart), "50")
})

test_that("the plan chart is held to the same tooth numbering as the status chart", {
  chart <- suppressWarnings(odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list()),
    plan = list(`16` = list(extractionPlan = TRUE), `91` = list())
  )))
  expect_identical(names(chart$plan), "16")
  expect_identical(chart_dropped(chart), "91")
})

test_that("a schema disagreement warns by default and is kept on the chart", {
  document <- list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list(mobility = "m9"))
  )
  expect_warning(
    chart <- odontogram_chart(document),
    "does not match the published payload schema"
  )
  expect_identical(
    chart_problems(chart),
    "/teeth/16/mobility: \"m9\" is not one of none, m1, m2, m3"
  )
  # The chart is still usable: the disagreement is reported, not fatal.
  expect_identical(chart$teeth$`16`$mobility, "m9")
})

test_that("validate = error refuses the document and validate = none skips the check", {
  document <- list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list(mobility = "m9"))
  )
  expect_error(odontogram_chart(document, validate = "error"), "/teeth/16/mobility")
  expect_silent(chart <- odontogram_chart(document, validate = "none"))
  # No problems recorded is not the same as no problems: `validate = "none"`
  # asked for no opinion, and the chart says where it came from.
  expect_identical(chart_problems(chart), character())
})

test_that("a long list of problems is summarised rather than dumped", {
  teeth <- stats::setNames(
    rep(list(list(mobility = "m9")), 12L),
    fdi_teeth()[1:12]
  )
  expect_warning(
    odontogram_chart(list(version = "2.22", globals = list(), teeth = teeth)),
    "and 2 more"
  )
})

test_that("a chart is refused when it is not a document at all", {
  expect_error(odontogram_chart("{}"), "must be a parsed chart document")
  expect_error(odontogram_chart(list(1, 2)), "must be a parsed chart document")
})

test_that("the accessors refuse anything that is not a chart", {
  expect_error(chart_problems(list()), "expected an `odontogram_chart`")
  expect_error(chart_dropped(42), "expected an `odontogram_chart`")
  expect_error(chart_source(NULL), "expected an `odontogram_chart`")
})

test_that("printing a chart says what is in it", {
  chart <- suppressWarnings(odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list(mobility = "m1"), `50` = list()),
    plan = list(`16` = list(extractionPlan = TRUE)),
    case = list(age = 54L)
  )))
  out <- paste(utils::capture.output(print(chart)), collapse = "\n")
  expect_match(out, "payload 2.22, 1 of 32 teeth charted", fixed = TRUE)
  expect_match(out, "teeth:   16", fixed = TRUE)
  expect_match(out, "plan:    1 teeth", fixed = TRUE)
  expect_match(out, "case:    present", fixed = TRUE)
  expect_match(out, "dropped: 50", fixed = TRUE)
  expect_match(out, "1 disagreement", fixed = TRUE)
})

test_that("an uncharted tooth is not counted as charted", {
  # A tooth key present with an empty record carries no finding. Counting it
  # would overstate how much of the mouth was examined.
  chart <- odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list(), `17` = list(mobility = "m1"))
  ))
  expect_match(
    paste(utils::capture.output(print(chart)), collapse = "\n"),
    "1 of 32 teeth charted",
    fixed = TRUE
  )
})
