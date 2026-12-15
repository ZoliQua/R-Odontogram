# Tooth wear.

chart_of <- function(teeth) {
  suppressWarnings(odontogram_chart(
    list(version = "2.22", globals = list(), teeth = teeth),
    validate = "none"
  ))
}

test_that("edge and cervical wear are counted apart", {
  # Different sites with different causes. A tooth may carry both, and one count
  # covering the two would hide which surface is going.
  chart <- chart_of(list(
    `11` = list(wearEdge = "attrition"),
    `13` = list(wearEdge = "erosion", wearCervical = "abrasion")
  ))
  got <- tooth_wear_distribution(chart)
  expect_identical(got$edge$teeth[got$edge$wear == "attrition"], 1L)
  expect_identical(got$edge$teeth[got$edge$wear == "erosion"], 1L)
  expect_identical(got$cervical$teeth[got$cervical$wear == "abrasion"], 1L)
})

test_that("every published value gets a row, at a count of zero if need be", {
  # Two mouths must give the same shape, or comparing them needs a join first.
  empty <- tooth_wear_distribution(chart_of(list()))
  expect_identical(empty$edge$wear, c("attrition", "erosion"))
  expect_identical(empty$cervical$wear, c("abrasion", "abfraction", "erosion"))
  expect_true(all(empty$edge$teeth == 0L))
})

test_that("`none` is not a kind of wear", {
  got <- tooth_wear_distribution(chart_of(list(`11` = list(wearEdge = "none"))))
  expect_false("none" %in% got$edge$wear)
  expect_identical(sum(got$edge$teeth), 0L)
})

test_that("the denominator is the teeth that could have been scored", {
  # A crowned tooth has had the surface that would have worn replaced. It is not
  # an unworn tooth -- it is one the examiner could not score, and leaving it in
  # the denominator would dilute every percentage computed from this.
  chart <- chart_of(list(
    `16` = list(restorationType = "crown"),
    `26` = list(toothSelection = "implant"),
    `36` = list(toothSubstrate = "radix"),
    `46` = list(toothSelection = "none")
  ))
  expect_identical(tooth_wear_distribution(chart)$eligible, 28L)
  expect_identical(tooth_wear_distribution(chart_of(list()))$eligible, 32L)
  expect_identical(
    tooth_wear_distribution(chart_of(list()), third_molars = FALSE)$eligible, 28L
  )
})

test_that("a milk tooth can wear and an edentulous mouth cannot", {
  expect_identical(
    tooth_wear_distribution(chart_of(list(
      `55` = list(), `16` = list(toothSelection = "milktooth", wearEdge = "attrition")
    )))$edge$teeth[[1L]],
    1L
  )

  edentulous <- stats::setNames(
    rep(list(list(toothSelection = "none")), 32L), fdi_teeth()
  )
  got <- tooth_wear_distribution(chart_of(edentulous))
  expect_identical(got$eligible, 0L)
  expect_identical(sum(got$edge$teeth), 0L)
})

test_that("wear on an ineligible tooth is not counted", {
  # The chart gates the axis, but a payload from elsewhere may carry the value
  # anyway. Counting it would report wear on a surface that is under a crown.
  chart <- chart_of(list(`16` = list(restorationType = "crown", wearEdge = "attrition")))
  expect_identical(sum(tooth_wear_distribution(chart)$edge$teeth), 0L)
})

test_that("the distribution refuses something that is not a chart", {
  expect_error(tooth_wear_distribution(list(a = 1)))
})
