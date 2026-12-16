chart_with <- function(json) read_odontogram(paste0(
  '{"version":"2.22","globals":{},"teeth":{', json, '}}'
))

calculus_on <- function(teeth) chart_with(
  paste(sprintf('"%s":{"calculus":true}', teeth), collapse = ",")
)

mobility_a <- chart_with('"16":{"mobility":"m2"},"26":{"mobility":"m1"},"36":{"mobility":"none"}')
mobility_b <- chart_with('"16":{"mobility":"m2"},"26":{"mobility":"m2"},"36":{"mobility":"none"}')

test_that("on an axis that always applies, the teeth both examiners found healthy are counted", {
  # `mobility` is ungated with skipValue `none`, so a tooth the document is
  # silent about was scored `none`. Dropping those would discard most of a
  # healthy mouth and leave the statistic resting on the few damaged teeth.
  cal <- calibrate_examiners(list(a = mobility_a, b = mobility_b), axis = "mobility")
  expect_false(cal$gated)
  expect_equal(cal$skip_value, "none")
  expect_equal(cal$units, 32L)
  expect_equal(cal$dropped, 0L)
  expect_equal(sum(cal$scores$a == "none"), 30L)
})

test_that("the category set comes from the contract, not from the data", {
  cal <- calibrate_examiners(list(a = mobility_a, b = mobility_b), axis = "mobility")
  expect_equal(cal$agreement$levels, axis_values("mobility")$value)
  # `m3` was never scored but is still on the scale.
  expect_true("m3" %in% cal$agreement$levels)
})

test_that("a gated axis scores the teeth somebody charted and drops only the rest", {
  # `calculus` is gated: the engine offers the field in some tooth and render
  # contexts and does not publish which. A tooth one examiner charted
  # demonstrably had the field, so the other's silence there is a real "none";
  # a tooth neither charted says nothing at all.
  a <- calculus_on(c("16", "26", "36", "46", "11"))
  b <- calculus_on(c("16", "26", "36", "21", "31"))
  cal <- calibrate_examiners(list(a = a, b = b), axis = "calculus")

  expect_true(cal$gated)
  expect_equal(cal$units, 7L)
  expect_equal(cal$dropped, 25L)
  expect_setequal(cal$scores$tooth, c("16", "26", "36", "46", "11", "21", "31"))
  # The one-sided findings are kept as disagreements, which is the whole point.
  expect_equal(sum(cal$scores$a != cal$scores$b), 4L)
})

test_that("counting a gated axis's silences as agreement invents the agreement", {
  a <- calculus_on(c("16", "26", "36", "46", "11"))
  b <- calculus_on(c("16", "26", "36"))
  honest <- calibrate_examiners(list(a = a, b = b), axis = "calculus")

  # The same data with every silence read as a charted "no calculus".
  teeth <- honest$teeth
  as_false <- function(chart) {
    table <- odontogram_table(chart, "tooth", include_skip = TRUE, complete = TRUE)
    value <- as.character(table$calculus[match(teeth, table$tooth)])
    value[is.na(value)] <- "FALSE"
    value
  }
  naive <- cohen_kappa(as_false(a), as_false(b), levels = c("FALSE", "TRUE"))

  expect_equal(honest$units, 5L)
  expect_equal(naive$n, 32L)
  # Twenty-seven teeth nobody examined turn no evidence of agreement into
  # "substantial agreement".
  expect_lt(honest$agreement$kappa, 0.1)
  expect_gt(naive$kappa, 0.6)
})

test_that("tooth presence is the one the published reduction defines", {
  # An extraction socket is a present position by the 2017 extent denominator,
  # and this must not invent a second answer. An implant is not.
  socket_a <- chart_with(
    '"16":{"toothSelection":"no-tooth-after-extraction"},"26":{"mobility":"m1"}'
  )
  socket_b <- chart_with(
    '"16":{"toothSelection":"no-tooth-after-extraction"},"26":{"mobility":"m2"}'
  )
  with_socket <- calibrate_examiners(list(a = socket_a, b = socket_b), axis = "mobility")
  expect_true("16" %in% with_socket$teeth)
  expect_equal(with_socket$units, 32L)

  implant <- chart_with('"16":{"toothSelection":"implant"}')

  with_implant <- calibrate_examiners(list(a = implant, b = mobility_b), axis = "mobility")
  expect_false("16" %in% with_implant$teeth)
  expect_equal(with_implant$units, 31L)
})

test_that("toothSelection calibrates like any other axis, because it has to be first", {
  a <- chart_with('"16":{"toothSelection":"no-tooth-after-extraction"}')
  b <- chart_with('"16":{"toothSelection":"implant"}')
  # They disagree about what is in the socket. The implant is outside the
  # present-tooth denominator, so comparing on it needs the teeth stated.
  cal <- calibrate_examiners(list(a = a, b = b), axis = "toothSelection",
                             teeth = c("16", "26", "36"))
  expect_equal(cal$units, 3L)
  expect_equal(cal$scores$a[cal$scores$tooth == "16"], "no-tooth-after-extraction")
  expect_equal(cal$scores$b[cal$scores$tooth == "16"], "implant")
})

test_that("an axis that is not one score per tooth is refused, with somewhere to go", {
  expect_error(
    calibrate_examiners(list(a = mobility_a, b = mobility_b), axis = "caries"),
    "is a `set` axis"
  )
  expect_error(
    calibrate_examiners(list(a = mobility_a, b = mobility_b), axis = "fillingMaterial"),
    "is a `restoration` axis"
  )
  expect_error(
    calibrate_examiners(list(a = mobility_a, b = mobility_b), axis = "nonsense"),
    "not a clinical axis"
  )
})

test_that("the statistic follows the number of examiners unless it is named", {
  two <- calibrate_examiners(list(a = mobility_a, b = mobility_b), axis = "mobility")
  expect_equal(two$statistic, "cohen")

  three <- calibrate_examiners(
    list(a = mobility_a, b = mobility_b, c = mobility_a), axis = "mobility"
  )
  expect_equal(three$statistic, "fleiss")
  expect_equal(three$agreement$raters, 3L)

  expect_error(
    calibrate_examiners(list(a = mobility_a, b = mobility_b, c = mobility_a),
                        axis = "mobility", statistic = "cohen"),
    "compares exactly two examiners"
  )
})

test_that("a weighted statistic needs the order stated even here", {
  expect_error(
    calibrate_examiners(list(a = mobility_a, b = mobility_b),
                        axis = "mobility", statistic = "weighted"),
    "`levels` is required"
  )
  cal <- calibrate_examiners(
    list(a = mobility_a, b = mobility_b), axis = "mobility",
    statistic = "weighted", levels = c("none", "m1", "m2", "m3")
  )
  expect_gt(
    cal$agreement$kappa,
    calibrate_examiners(list(a = mobility_a, b = mobility_b), axis = "mobility")$agreement$kappa
  )
})

test_that("several subjects are paired by name, and a mismatch is refused", {
  cal <- calibrate_examiners(
    list(
      a = list(p1 = mobility_a, p2 = mobility_a),
      b = list(p1 = mobility_b, p2 = mobility_a)
    ),
    axis = "mobility"
  )
  expect_equal(cal$subjects, c("p1", "p2"))
  expect_equal(cal$units, 64L)
  expect_equal(sum(cal$scores$a != cal$scores$b), 1L)

  expect_error(
    calibrate_examiners(
      list(a = list(p1 = mobility_a), b = list(p2 = mobility_b)),
      axis = "mobility"
    ),
    "did not read the same subjects"
  )
})

test_that("the examiners have to be named and there have to be two of them", {
  expect_error(
    calibrate_examiners(list(mobility_a, mobility_b), axis = "mobility"),
    "must be named"
  )
  expect_error(
    calibrate_examiners(list(a = mobility_a), axis = "mobility"),
    "at least two"
  )
  expect_error(
    calibrate_examiners(list(a = mobility_a, b = "not a chart"), axis = "mobility"),
    "neither a chart nor a list of charts"
  )
  expect_error(
    calibrate_examiners(list(a = list(mobility_a), b = list(mobility_b)), axis = "mobility"),
    "named by subject"
  )
})

test_that("the teeth in scope are checked against the FDI set", {
  expect_error(
    calibrate_examiners(list(a = mobility_a, b = mobility_b),
                        axis = "mobility", teeth = c("16", "99")),
    "`99` is not"
  )
  cal <- calibrate_examiners(list(a = mobility_a, b = mobility_b),
                             axis = "mobility", third_molars = FALSE)
  expect_equal(cal$units, 28L)
  expect_false(any(c("18", "28", "38", "48") %in% cal$teeth))
})

test_that("a gated axis nobody charted is refused rather than scored", {
  bare <- chart_with('"16":{"mobility":"m1"}')
  expect_error(
    calibrate_examiners(list(a = bare, b = bare), axis = "calculus"),
    "no examiner charted it on any tooth"
  )
})
