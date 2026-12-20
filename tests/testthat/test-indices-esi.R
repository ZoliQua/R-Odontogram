chart_of <- function(teeth) suppressWarnings(odontogram_chart(
  list(version = "2.22", globals = list(), teeth = teeth), validate = "none"))

at <- function(..., margin = NULL) {
  depths <- list(...)
  perio <- list(pd = depths)
  if (!is.null(margin)) perio$gm <- margin
  list(perio = perio)
}

test_that("extent and severity are computed over the charted sites", {
  # Four sites: 1, 2, 4 and 6 mm. With the published threshold of 1 mm, three
  # are affected and their mean is 4.
  chart <- chart_of(list(`16` = at(MB = 1L, B = 2L, DB = 4L, DL = 6L)))
  esi <- extent_severity_index(chart)
  expect_identical(esi[["sites_examined"]], 4)
  expect_identical(esi[["sites_affected"]], 3)
  expect_identical(esi[["extent"]], 75)
  expect_identical(esi[["severity"]], 4)
})

test_that("the threshold is strict, so a site at the cut is not affected", {
  chart <- chart_of(list(`16` = at(MB = 1L, B = 1L)))
  esi <- extent_severity_index(chart)
  expect_identical(esi[["sites_affected"]], 0)
  expect_identical(esi[["extent"]], 0)
})

test_that("a healthy mouth has an extent of zero and no severity at all", {
  chart <- chart_of(list(`16` = at(MB = 1L, B = 1L), `26` = at(MB = 1L)))
  esi <- extent_severity_index(chart)
  expect_identical(esi[["extent"]], 0)
  expect_identical(esi[["severity"]], NA_real_)
  expect_false(is.nan(esi[["severity"]]))
  expect_identical(esi[["sites_examined"]], 3)
})

test_that("an unexamined mouth has no extent either", {
  chart <- chart_of(list(`16` = list(), `26` = list()))
  esi <- extent_severity_index(chart)
  expect_identical(esi[["sites_examined"]], 0)
  expect_identical(esi[["extent"]], NA_real_)
  expect_identical(esi[["severity"]], NA_real_)
})

test_that("the two scores are independent of each other", {
  # Same extent, different severity: the pair carries information a single
  # score could not, which is the whole argument of the 1986 paper.
  mild <- chart_of(list(`16` = at(MB = 1L, B = 3L)))
  severe <- chart_of(list(`16` = at(MB = 1L, B = 9L)))
  expect_identical(
    extent_severity_index(mild)[["extent"]],
    extent_severity_index(severe)[["extent"]]
  )
  expect_lt(
    extent_severity_index(mild)[["severity"]],
    extent_severity_index(severe)[["severity"]]
  )
})

test_that("a different threshold gives a different index", {
  chart <- chart_of(list(`16` = at(MB = 2L, B = 3L, DB = 5L, DL = 7L)))
  published <- extent_severity_index(chart, threshold = 1)
  stricter <- extent_severity_index(chart, threshold = 4)
  expect_identical(published[["extent"]], 100)
  expect_identical(stricter[["extent"]], 50)
  expect_lt(published[["severity"]], stricter[["severity"]])
})

test_that("recession counts, because attachment loss is depth plus margin", {
  shallow_pocket <- at(MB = 2L)
  with_recession <- at(MB = 2L, margin = list(MB = 5L))
  expect_identical(
    extent_severity_index(chart_of(list(`16` = shallow_pocket)))[["severity"]],
    2
  )
  expect_identical(
    extent_severity_index(chart_of(list(`16` = with_recession)))[["severity"]],
    7
  )
})

test_that("a site is affected on attachment loss, not on pocket depth", {
  # A 1 mm sulcus with 5 mm of recession: the pocket is healthy, the
  # attachment is not. An index that read `pd` here would call this mouth
  # unaffected and report no severity at all.
  receded <- at(MB = 1L, margin = list(MB = 5L))
  esi <- extent_severity_index(chart_of(list(`16` = receded)))
  expect_identical(esi[["sites_affected"]], 1)
  expect_identical(esi[["extent"]], 100)
  expect_identical(esi[["severity"]], 6)
})

test_that("third molars can be excluded from the index", {
  chart <- chart_of(list(`18` = at(MB = 9L), `16` = at(MB = 2L)))
  with <- extent_severity_index(chart, third_molars = TRUE)
  without <- extent_severity_index(chart, third_molars = FALSE)
  expect_identical(with[["sites_examined"]], 2)
  expect_identical(without[["sites_examined"]], 1)
  expect_identical(without[["severity"]], 2)
})

test_that("the published half-mouth reduction composes with partial_mouth()", {
  # Deep loss confined to the lingual sites the two-site protocol never sees.
  deep_lingual <- at(MB = 1L, B = 1L, ML = 8L, L = 8L, DL = 8L)
  chart <- chart_of(list(`16` = deep_lingual, `21` = deep_lingual))
  full <- extent_severity_index(chart)
  reduced <- extent_severity_index(partial_mouth(chart, "ramfjord")$chart)
  expect_gt(full[["extent"]], reduced[["extent"]])
  expect_identical(reduced[["extent"]], 0)
  expect_identical(reduced[["severity"]], NA_real_)
})

test_that("extent_severity_index() rejects bad input", {
  chart <- chart_of(list(`16` = at(MB = 3L)))
  expect_error(extent_severity_index(list()))
  expect_error(extent_severity_index(chart, threshold = "1"), "millimetres")
  expect_error(extent_severity_index(chart, threshold = c(1, 2)), "millimetres")
  expect_error(extent_severity_index(chart, threshold = NA_real_), "millimetres")
  expect_error(extent_severity_index(chart, third_molars = "yes"))
})
