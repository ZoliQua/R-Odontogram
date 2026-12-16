test_that("the exact interval is the one stats::binom.test reports", {
  # Checked against R's own implementation rather than against itself: the
  # qbeta inversion is the Clopper-Pearson interval, and if it were not, every
  # prevalence in the package would carry a wrong interval silently.
  for (n in c(1L, 5L, 40L, 137L)) {
    for (k in unique(c(0L, 1L, n %/% 2L, n - 1L, n))) {
      if (k < 0L || k > n) next
      expect_equal(
        exact_binomial_ci(k, n),
        as.numeric(stats::binom.test(k, n)$conf.int),
        tolerance = 1e-10,
        info = sprintf("k = %d, n = %d", k, n)
      )
    }
  }
})

test_that("the interval has width where a Wald interval has none", {
  # p = 0 from forty patients is the commonest single result in a caries
  # survey, and the approximation reports it with no uncertainty at all.
  interval <- exact_binomial_ci(0L, 40L)
  expect_equal(interval[[1L]], 0)
  expect_gt(interval[[2L]], 0)
  # The closed form of the exact upper bound at k = 0.
  expect_equal(interval[[2L]], 1 - 0.025^(1 / 40))

  top <- exact_binomial_ci(40L, 40L)
  expect_equal(top[[2L]], 1)
  expect_lt(top[[1L]], 1)
})

test_that("nothing examined gives no interval rather than a wrong one", {
  expect_equal(exact_binomial_ci(0L, 0L), c(NA_real_, NA_real_))
})

test_that("a wider confidence level gives a wider interval", {
  narrow <- exact_binomial_ci(5L, 20L, 0.80)
  wide <- exact_binomial_ci(5L, 20L, 0.99)
  expect_gt(narrow[[1L]], wide[[1L]])
  expect_lt(narrow[[2L]], wide[[2L]])
})

# ---------------------------------------------------------------------------

test_that("every tooth position carries an interval, and an unexamined one does not", {
  charts <- list(
    odontogram_chart(list(version = "2.22", globals = list(),
      teeth = list(`16` = list(caries = list("caries-occlusal"))))),
    odontogram_chart(list(version = "2.22", globals = list(),
      teeth = list(`16` = list(toothSelection = "none"))))
  )
  prevalence <- cohort_prevalence(charts, "decayed")
  expect_true(all(c("conf_low", "conf_high") %in% names(prevalence)))

  sixteen <- prevalence[prevalence$tooth == "16", ]
  expect_equal(sixteen$n, 1L)
  expect_equal(sixteen$prevalence, 1)
  # One patient: the interval must not claim certainty.
  expect_lt(sixteen$conf_low, 1)
  expect_equal(sixteen$conf_high, 1)
})

test_that("a position every chart found sound still has an upper bound", {
  charts <- replicate(
    20L,
    odontogram_chart(list(version = "2.22", globals = list(), teeth = list())),
    simplify = FALSE
  )
  prevalence <- cohort_prevalence(charts, "decayed")
  row <- prevalence[prevalence$tooth == "16", ]
  expect_equal(row$k, 0L)
  expect_equal(row$prevalence, 0)
  expect_equal(row$conf_low, 0)
  expect_gt(row$conf_high, 0)
})

test_that("cohort_prevalence checks its confidence level", {
  charts <- list(odontogram_chart(list(version = "2.22", globals = list(), teeth = list())))
  expect_error(cohort_prevalence(charts, "decayed", conf_level = 0), "between 0 and 1")
  expect_error(cohort_prevalence(charts, "decayed", conf_level = 1), "between 0 and 1")
})

# ---------------------------------------------------------------------------

skewed <- c(rep(0, 60), rep(1, 8), 2, 2, 3, 4, 5, 7, 8, 9, 11, 14)

test_that("a caries distribution reports its own shape", {
  shape <- dmft_distribution(skewed)
  expect_equal(shape$n, length(skewed))
  expect_equal(shape$mean, mean(skewed))
  expect_equal(shape$variance, stats::var(skewed))
  expect_equal(shape$dispersion, stats::var(skewed) / mean(skewed))
  expect_equal(shape$zeros, 60L)
  expect_equal(shape$zeros_proportion, 60 / length(skewed))
  expect_equal(sum(shape$counts$people), length(skewed))
  expect_equal(shape$sic, sic_index(skewed))
})

test_that("the mean's interval is about the mean and the zeros' is exact", {
  shape <- dmft_distribution(skewed)
  n <- length(skewed)
  tq <- stats::qt(0.975, n - 1L)
  expect_equal(
    c(shape$mean_conf_low, shape$mean_conf_high),
    mean(skewed) + c(-1, 1) * tq * sqrt(stats::var(skewed) / n)
  )
  expect_equal(
    c(shape$zeros_conf_low, shape$zeros_conf_high),
    exact_binomial_ci(60L, n)
  )
})

test_that("a Poisson population is not flagged, and the test keeps its size", {
  set.seed(42)
  # Rejection rate under a true Poisson should sit near the 5% it claims.
  rejected <- mean(replicate(400L, {
    shape <- dmft_distribution(stats::rpois(200L, 1.5))
    shape$poisson_p_value < 0.05
  }))
  expect_lt(rejected, 0.12)
  expect_gt(rejected, 0.01)
})

test_that("a two-population mouth is flagged, with the direction named", {
  shape <- dmft_distribution(skewed)
  expect_lt(shape$poisson_p_value, 0.001)
  expect_equal(shape$zeros_direction, "excess")
  expect_gt(shape$zeros_proportion, shape$zeros_poisson)
  expect_equal(shape$zeros_excess, shape$zeros_proportion - shape$zeros_poisson)
})

test_that("overdispersion alone also rejects, which is why the test is not named for zero inflation", {
  # Negative-binomial counts have NO structural zeros, and the score test
  # rejects anyway, because a long tail produces excess zeros by itself. A
  # function reporting this as "zero inflation detected" would mislead every
  # reader; `dispersion` is what separates the two stories.
  set.seed(9)
  overdispersed <- stats::rnbinom(400L, mu = 1.5, size = 0.5)
  shape <- dmft_distribution(overdispersed)
  expect_lt(shape$poisson_p_value, 0.01)
  expect_equal(shape$zeros_direction, "excess")
  expect_gt(shape$dispersion, 2)
})

test_that("a fractional DMFT gets no count test rather than a meaningless one", {
  shape <- dmft_distribution(c(0, 0.5, 1.5, 2.25, 0))
  expect_true(is.na(shape$poisson_statistic))
  expect_true(is.na(shape$poisson_p_value))
  expect_equal(shape$zeros_direction, "none")
  # The parts that do not need whole numbers are still reported.
  expect_equal(shape$mean, mean(c(0, 0.5, 1.5, 2.25, 0)))
})

test_that("a caries-free population needs no test to say so", {
  shape <- dmft_distribution(rep(0, 30))
  expect_equal(shape$mean, 0)
  expect_equal(shape$zeros_proportion, 1)
  expect_equal(shape$zeros_poisson, 1)
  expect_true(is.na(shape$poisson_p_value))
  expect_equal(shape$zeros_conf_high, 1)
  expect_lt(shape$zeros_conf_low, 1)
})

test_that("a distribution refuses what is not one", {
  expect_error(dmft_distribution("3"), "must be a numeric vector")
  expect_error(dmft_distribution(numeric()), "no individual had an assessable mouth")
  expect_error(dmft_distribution(c(NA_real_, NA_real_)), "no individual had an assessable mouth")
  expect_error(dmft_distribution(c(1, -1)), "cannot be negative")
  expect_error(dmft_distribution(c(1, 2), conf_level = 1.5), "between 0 and 1")
})
