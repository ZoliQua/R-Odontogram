test_that("the axis table is the specification's own axis list", {
  declared <- spec_json("axes.json")$axes
  axes <- odontogram_axes()

  expect_identical(nrow(axes), length(declared))
  expect_identical(axes$axis, vapply(declared, function(a) a$id, character(1)))
  expect_false(anyDuplicated(axes$axis) > 0L)
  expect_setequal(axes$kind, c("enum", "set", "boolean", "restoration"))
})

test_that("every axis names a field the payload schema actually carries", {
  axes <- odontogram_axes()
  tooth <- spec_json("payload.schema.json")$`$defs`$tooth$properties

  expect_true(all(axes$field %in% names(tooth)))

  # A restoration axis is only usable if the surfaces it points at exist too.
  restorations <- axes[axes$kind == "restoration", ]
  expect_gt(nrow(restorations), 0L)
  expect_false(anyNA(restorations$surfaces_field))
  expect_true(all(restorations$surfaces_field %in% names(tooth)))
})

test_that("the vocabulary R reads is the vocabulary the payload can carry", {
  # axes.json and payload.schema.json are generated from the same registry but
  # by two different generators. This is the test that they agree: every value
  # this package will accept on an axis is a value the schema permits on that
  # field, in the same order -- which is what makes the declared order safe to
  # use as factor levels.
  axes <- odontogram_axes()
  tooth <- spec_json("payload.schema.json")$`$defs`$tooth$properties

  for (i in seq_len(nrow(axes))) {
    axis <- axes$axis[i]
    field <- tooth[[axes$field[i]]]
    schema_values <- switch(axes$kind[i],
      set = field$items$enum,
      field$enum
    )
    if (identical(axes$kind[i], "boolean")) {
      expect_identical(field$type, "boolean", info = axis)
      expect_identical(nrow(axis_values(axis)), 0L, info = axis)
      next
    }
    expect_identical(axis_values(axis)$value, schema_values, info = axis)
  }
})

test_that("every axis value carries a code and a display name", {
  for (axis in odontogram_axes()$axis) {
    values <- axis_values(axis)
    if (nrow(values) == 0L) next
    expect_false(anyNA(values$code), info = axis)
    expect_false(anyNA(values$display), info = axis)
    # The code written into the payload is the code published in the engine's
    # CodeSystem; a mismatch would mean R exports a different code than the
    # engine does for the same finding.
    expect_identical(values$value, values$code, info = axis)
  }
})

test_that("a skip value is a declared value of its own axis", {
  axes <- odontogram_axes()
  with_skip <- axes[!is.na(axes$skip_value), ]
  expect_gt(nrow(with_skip), 0L)
  for (i in seq_len(nrow(with_skip))) {
    expect_true(
      with_skip$skip_value[i] %in% axis_values(with_skip$axis[i])$value,
      info = with_skip$axis[i]
    )
  }
})

test_that("axis_factor levels an axis in the specification's order", {
  f <- axis_factor(c("m3", "m1", "m2"), "mobility")
  expect_s3_class(f, "factor")
  expect_identical(levels(f), c("m1", "m2", "m3"))
  # Ordered by severity, not alphabetically -- `sort` has to agree with the
  # clinical order for a table or a plot to come out right.
  expect_identical(as.character(sort(f)), c("m1", "m2", "m3"))
})

test_that("the skip value means not charted, and can be kept when it matters", {
  expect_identical(as.character(axis_factor("none", "mobility")), NA_character_)
  expect_false("none" %in% levels(axis_factor("m1", "mobility")))

  kept <- axis_factor(c("none", "m1"), "mobility", include_skip = TRUE)
  expect_identical(levels(kept), c("none", "m1", "m2", "m3"))
  expect_identical(as.character(kept), c("none", "m1"))
})

test_that("not charted survives as NA, and an undeclared value is refused", {
  expect_identical(as.character(axis_factor(c(NA, "m1"), "mobility")), c(NA, "m1"))
  expect_error(axis_factor("grade-1", "mobility"), "not declared values of axis `mobility`")
  expect_error(axis_factor("grade-1", "mobility"), "none, m1, m2, m3")
})

test_that("a boolean axis is refused rather than silently levelled", {
  expect_error(axis_factor(TRUE, "calculus"), "boolean axis")
  expect_error(axis_factor("yes", "calculus"), "no vocabulary to level")
})

test_that("an unknown axis names the specification it is not in", {
  expect_error(axis_values("perioStage"), "not a clinical axis")
  expect_error(axis_values("perioStage"), spec_info()$engine$version, fixed = TRUE)
})

test_that("axis_labels keys the display names by the charted value", {
  labels <- axis_labels("mods")
  expect_identical(names(labels), axis_values("mods")$value)
  expect_identical(unname(labels), axis_values("mods")$display)
})

test_that("the gated axes are reported, because their absence cannot be read", {
  axes <- odontogram_axes()
  # The engine filters these by tooth and render context and does not publish
  # the predicate, so "absent" is ambiguous for them. If re-vendoring ever
  # empties this set, the ambiguity note in the docs has become wrong.
  expect_gt(sum(axes$gated), 0L)
  expect_true("rootCaries" %in% axes$axis[axes$gated])
})

test_that("the measurement fields are deliberately not axes", {
  # These are graded readings, not vocabulary: they carry no closed value list
  # and so no axis. The tidy bridge reads them per surface and per site; this
  # test is what notices if a future spec release promotes one to an axis.
  measurements <- c(
    "cariesSeverity", "radiographicDepth", "fillingDefect", "perio",
    "furcation", "plaque", "pi", "gi", "mpi", "mbi", "kg"
  )
  tooth <- spec_json("payload.schema.json")$`$defs`$tooth$properties
  expect_true(all(measurements %in% names(tooth)))
  expect_length(intersect(measurements, odontogram_axes()$field), 0L)
})
