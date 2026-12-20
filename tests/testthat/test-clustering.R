chart_of <- function(teeth) suppressWarnings(odontogram_chart(
  list(version = "2.22", globals = list(), teeth = teeth), validate = "none"))

# A mouth whose every probed site carries the same depth, so the within-mouth
# variance is exactly zero and the clustering is total.
uniform_mouth <- function(depth, teeth = c("16", "26", "36", "46")) {
  records <- lapply(teeth, function(...) list(perio = list(pd = list(
    MB = as.integer(depth), B = as.integer(depth), DB = as.integer(depth),
    ML = as.integer(depth), L = as.integer(depth), DL = as.integer(depth)
  ))))
  chart_of(stats::setNames(records, teeth))
}

# A mouth with the same spread of depths as every other, so the between-mouth
# variance is zero.
patterned_mouth <- function(teeth = c("16", "26", "36", "46")) {
  records <- lapply(teeth, function(...) list(perio = list(pd = list(
    MB = 2L, B = 3L, DB = 4L, ML = 5L, L = 6L, DL = 7L
  ))))
  chart_of(stats::setNames(records, teeth))
}

test_that("total clustering costs everything but one observation per mouth", {
  # Four mouths, 24 sites each, every site in a mouth identical. The ICC is 1,
  # so the 96 sites are worth the four mouths they came from and no more.
  charts <- list(a = uniform_mouth(2), b = uniform_mouth(4),
                 c = uniform_mouth(6), d = uniform_mouth(8))
  result <- design_effect(charts, "pd", "site")
  expect_identical(result[["clusters"]], 4)
  expect_identical(result[["units"]], 96)
  expect_identical(result[["mean_cluster_size"]], 24)
  expect_equal(result[["icc"]], 1)
  expect_equal(result[["design_effect"]], 24)
  expect_equal(result[["effective_n"]], 4)
})

test_that("identical mouths show no clustering and cost nothing", {
  charts <- list(a = patterned_mouth(), b = patterned_mouth(),
                 c = patterned_mouth())
  result <- design_effect(charts, "pd", "site")
  expect_identical(result[["icc"]], 0)
  expect_identical(result[["design_effect"]], 1)
  expect_identical(result[["effective_n"]], result[["units"]])
})

test_that("a truncated correlation is reported beside the raw estimate", {
  # Between-mouth variance comes out negative here. The truncation to zero is
  # a reading decision, so the untruncated value stays visible.
  charts <- list(a = patterned_mouth(), b = patterned_mouth(),
                 c = patterned_mouth())
  result <- design_effect(charts, "pd", "site")
  expect_identical(result[["icc"]], 0)
  expect_lte(result[["icc_raw"]], 0)
  expect_false(identical(result[["icc_raw"]], result[["icc"]]))
})

test_that("one mouth cannot yield a between-mouth correlation", {
  result <- design_effect(list(a = uniform_mouth(4)), "pd", "site")
  expect_identical(result[["clusters"]], 1)
  expect_identical(result[["units"]], 24)
  expect_true(is.na(result[["icc"]]))
  expect_true(is.na(result[["design_effect"]]))
  expect_true(is.na(result[["effective_n"]]))
})

test_that("a cohort with nothing charted is an error from one place only", {
  # `odontogram_model()` already refuses this, and `design_effect()` does not
  # second-guess it with an all-NA row that would read like a result.
  charts <- list(a = chart_of(list(`16` = list())),
                 b = chart_of(list(`16` = list())))
  expect_error(design_effect(charts, "pd", "site"), "nothing to model")
})

test_that("a logical outcome is read as zero and one", {
  bleeding <- function(sites) chart_of(list(`16` = list(perio = list(
    pd = list(MB = 4L, B = 4L, DB = 4L), bop = as.list(sites)
  ))))
  charts <- list(
    a = bleeding(c("MB", "B", "DB")), b = bleeding(character(0)),
    c = bleeding(c("MB", "B", "DB")), d = bleeding(character(0))
  )
  result <- design_effect(charts, "bop", "site")
  expect_identical(result[["units"]], 12)
  expect_equal(result[["icc"]], 1)
})

test_that("an outcome that is not a number is refused, not coerced", {
  present <- function() chart_of(list(
    `16` = list(toothSelection = "tooth-base"),
    `26` = list(toothSelection = "implant")
  ))
  charts <- list(a = present(), b = present())
  expect_error(
    design_effect(charts, "tooth_selection", "tooth"),
    "intraclass correlation needs a numeric or logical outcome"
  )
})

test_that("design_effect() passes its own arguments on to be checked", {
  charts <- list(a = uniform_mouth(4), b = uniform_mouth(6))
  expect_error(design_effect(charts, "no_such_column", "site"))
  expect_error(design_effect(charts, "pd", "nonsense"))
})

test_that("unequal mouths use m0, not the average cluster size", {
  # Two sites in one mouth, four in the other. The analysis-of-variance m0 is
  # (6 - 20/6) / 1 = 2.667, while the arithmetic mean is 3, and the two give
  # different correlations. The value below is hand-computed from the formula.
  small <- chart_of(list(`16` = list(perio = list(pd = list(MB = 2L, B = 4L)))))
  large <- chart_of(list(`16` = list(perio = list(
    pd = list(MB = 10L, B = 10L, DB = 10L, ML = 10L)
  ))))
  result <- design_effect(list(a = small, b = large), "pd", "site")
  expect_identical(result[["units"]], 6)
  expect_identical(result[["mean_cluster_size"]], 3)
  expect_equal(result[["icc"]], 0.9798489, tolerance = 1e-6)
  expect_equal(result[["design_effect"]], 2.959698, tolerance = 1e-6)
})

test_that("the model frame carries no missing outcome to filter out", {
  # `design_effect()` deliberately does not filter `NA`s, because
  # `odontogram_model()` never hands it any. If that ever changes, this fails
  # before a silent mean over missing values can.
  partial <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 4L))),
    `26` = list(perio = list(pd = list(MB = 5L, B = 6L)))
  ))
  frame <- odontogram_model(list(a = partial, b = partial), outcome = "pd",
                            level = "site", fit = FALSE)$data
  expect_identical(nrow(frame), 6L)
  expect_false(anyNA(frame$pd))
})

test_that("the required sample grows with the design effect", {
  no_clustering <- sample_size_clustered(400, icc = 0, cluster_size = 6)
  expect_identical(no_clustering[["design_effect"]], 1)
  expect_identical(no_clustering[["units_required"]], 400)
  expect_identical(no_clustering[["clusters_required"]], 67)

  clustered <- sample_size_clustered(400, icc = 0.3, cluster_size = 6)
  expect_identical(clustered[["design_effect"]], 2.5)
  expect_identical(clustered[["units_required"]], 1000)
  expect_identical(clustered[["clusters_required"]], 167)
})

test_that("perfect correlation makes every extra site worthless", {
  # With an ICC of 1 the patient count equals the independent sample size: no
  # number of sites per mouth helps.
  result <- sample_size_clustered(400, icc = 1, cluster_size = 6)
  expect_identical(result[["design_effect"]], 6)
  expect_identical(result[["clusters_required"]], 400)
})

test_that("required counts round up, never down", {
  # 7 * 1.3 is 9.1. Rounding gives 9, which is a study short of what the
  # calculation asked for, and 10 / 4 mouths rounds to 2 rather than 3.
  result <- sample_size_clustered(7, icc = 0.1, cluster_size = 4)
  expect_identical(result[["design_effect"]], 1.3)
  expect_identical(result[["units_required"]], 10)
  expect_identical(result[["clusters_required"]], 3)

  exact <- sample_size_clustered(10, icc = 0.1, cluster_size = 4)
  expect_identical(exact[["units_required"]], 13)
  expect_identical(exact[["clusters_required"]], 4)
})

test_that("sample_size_clustered() refuses impossible arguments", {
  expect_error(sample_size_clustered(0, 0.2, 6), "n_independent")
  expect_error(sample_size_clustered(400, 1.2, 6), "icc")
  expect_error(sample_size_clustered(400, -0.1, 6), "icc")
  expect_error(sample_size_clustered(400, 0.2, 0), "cluster_size")
  expect_error(sample_size_clustered(400, 0.2, NA), "cluster_size")
  expect_error(sample_size_clustered("400", 0.2, 6), "n_independent")
  expect_error(sample_size_clustered(400, 0.2, c(4, 6)), "cluster_size")
})
