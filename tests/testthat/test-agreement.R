# Shrout & Fleiss (1979), Table 1: six targets rated by four judges. The paper
# publishes all six intraclass correlations for this matrix, so it checks the
# data and the formulas against each other -- if either were wrong they would
# not land on the published values together.
sf_judges <- matrix(c(
   9, 2, 5, 8,
   6, 1, 3, 2,
   8, 4, 6, 8,
   7, 1, 2, 6,
  10, 5, 6, 9,
   6, 2, 4, 7
), nrow = 6, byrow = TRUE)

test_that("all six Shrout & Fleiss forms reproduce the published values", {
  expect_equal(round(icc(sf_judges, "oneway", unit = "single")$icc, 2), 0.17)
  expect_equal(round(icc(sf_judges, "twoway", "agreement", "single")$icc, 2), 0.29)
  expect_equal(round(icc(sf_judges, "twoway", "consistency", "single")$icc, 2), 0.71)
  expect_equal(round(icc(sf_judges, "oneway", unit = "average")$icc, 2), 0.44)
  expect_equal(round(icc(sf_judges, "twoway", "agreement", "average")$icc, 2), 0.62)
  expect_equal(round(icc(sf_judges, "twoway", "consistency", "average")$icc, 2), 0.91)
})

test_that("each form names itself, so the result says which one was computed", {
  expect_equal(icc(sf_judges, "oneway", unit = "single")$form, "ICC(1,1)")
  expect_equal(icc(sf_judges, "twoway", "agreement", "single")$form, "ICC(2,1)")
  expect_equal(icc(sf_judges, "twoway", "consistency", "single")$form, "ICC(3,1)")
  expect_equal(icc(sf_judges, "twoway", "agreement", "average")$form, "ICC(2,k)")
})

test_that("consistency never reports less than agreement", {
  # It ignores a constant examiner offset, so it cannot be the smaller of the
  # two. Reaching for it where agreement is meant is the common error and it is
  # always the flattering one.
  agree <- icc(sf_judges, "twoway", "agreement", "single")$icc
  consist <- icc(sf_judges, "twoway", "consistency", "single")$icc
  expect_gt(consist, agree)
})

test_that("an examiner reading a constant 2 mm deep is reliable by consistency and not by agreement", {
  pd <- c(2, 3, 4, 5, 3, 6, 4, 2, 5, 3)
  shifted <- cbind(pd, pd + 2)
  # The offset is noiseless, which is the point: the ranking is identical and
  # the readings never coincide. R warns that its F test is meaningless on a
  # residual variance of zero, which is true and is not what is under test.
  expect_equal(suppressWarnings(icc(shifted, "twoway", "consistency", "single")$icc), 1)
  expect_lt(suppressWarnings(icc(shifted, "twoway", "agreement", "single")$icc), 0.6)
})

test_that("a one-way model refuses to pretend it can separate an examiner effect", {
  expect_warning(
    icc(sf_judges, "oneway", "consistency", "single"),
    "does not apply"
  )
})

test_that("the agreement forms mark their interval as approximate", {
  expect_false(icc(sf_judges, "twoway", "agreement", "single")$conf_exact)
  expect_true(icc(sf_judges, "twoway", "consistency", "single")$conf_exact)
  expect_true(icc(sf_judges, "oneway", unit = "single")$conf_exact)
})

test_that("an intraclass correlation needs a complete design and says so", {
  expect_error(icc(matrix(1:2, nrow = 1L)), "at least two subjects")
  expect_error(icc(matrix(as.character(1:8), nrow = 4L)), "numeric matrix")
})

# ---------------------------------------------------------------------------

test_that("Cohen's kappa is the chance-corrected proportion it claims to be", {
  a <- c("sound", "caries", "caries", "filled", "sound", "caries")
  b <- c("sound", "caries", "filled", "filled", "sound", "caries")
  lv <- c("sound", "caries", "filled")
  k <- cohen_kappa(a, b, levels = lv)
  expect_equal(k$kappa, (k$observed - k$expected) / (1 - k$expected))
  expect_equal(k$observed, 5 / 6)
  expect_equal(k$n, 6L)
})

test_that("perfect agreement is 1 and a subject scored by only one examiner is dropped", {
  a <- c("m0", "m1", "m2", "m3", NA)
  b <- c("m0", "m1", "m2", "m3", "m1")
  k <- cohen_kappa(a, b, levels = c("m0", "m1", "m2", "m3"))
  expect_equal(k$kappa, 1)
  expect_equal(k$n, 4L)
})

test_that("a score off the scale is a data error, not a disagreement", {
  expect_error(
    cohen_kappa(c("m0", "m9"), c("m0", "m1"), levels = c("m0", "m1")),
    "not on the scale"
  )
})

test_that("a scale with nothing to agree about is refused rather than scored", {
  expect_error(
    cohen_kappa(rep("m0", 5), rep("m0", 5), levels = c("m0", "m1")),
    "expected agreement is 1"
  )
  expect_error(
    cohen_kappa(c("a", "b"), c("a", "b"), levels = "a"),
    "at least two categories"
  )
  expect_error(cohen_kappa(c("a", "b"), "a"), "same length")
  expect_error(cohen_kappa(c(NA, NA), c("a", "b"), levels = c("a", "b")), "nothing to agree about")
})

# ---------------------------------------------------------------------------

test_that("weighted kappa will not invent an order the contract does not publish", {
  # `axes.json` declares `kind` for every axis and lists its values in a fixed
  # order, but nothing in it says which enums are graded. Defaulting to the
  # list order would weight `restorationMaterial` by its position.
  expect_error(
    weighted_kappa(c("m0", "m1"), c("m0", "m2")),
    "`levels` is required"
  )
  expect_true(is.null(axis_spec("mobility")$ordinal))
  expect_true(is.null(axis_spec("restorationMaterial")$ordinal))
})

test_that("a near miss counts for more than a distant one", {
  lv <- c("m0", "m1", "m2", "m3")
  near <- weighted_kappa(c("m0", "m1", "m2", "m3"), c("m0", "m1", "m1", "m3"), levels = lv)
  far <- weighted_kappa(c("m0", "m1", "m2", "m3"), c("m0", "m1", "m0", "m3"), levels = lv)
  expect_gt(near$kappa, far$kappa)
  expect_gt(
    weighted_kappa(c("m0", "m1", "m2", "m3"), c("m0", "m1", "m1", "m3"), levels = lv)$kappa,
    cohen_kappa(c("m0", "m1", "m2", "m3"), c("m0", "m1", "m1", "m3"), levels = lv)$kappa
  )
})

test_that("on a two-category scale every weighting collapses to the unweighted kappa", {
  # Algebraically exact: with two categories the single off-diagonal weight
  # cancels between numerator and denominator, so kappa does not depend on it.
  x <- c("a", "b", "a", "a", "b", "b", "a", "b", "a", "a")
  y <- c("a", "b", "b", "a", "b", "a", "a", "b", "a", "b")
  plain <- cohen_kappa(x, y, levels = c("a", "b"))$kappa
  expect_equal(weighted_kappa(x, y, levels = c("a", "b"), weights = "linear")$kappa, plain)
  expect_equal(weighted_kappa(x, y, levels = c("a", "b"), weights = "quadratic")$kappa, plain)
  expect_equal(
    weighted_kappa(x, y, levels = c("a", "b"),
                   weights = matrix(c(1, 0.37, 0.37, 1), nrow = 2L))$kappa,
    plain
  )
})

test_that("a grade missing from the middle of the scale inflates the kappa; one at the end does not", {
  p <- c("0", "0", "1", "1", "3", "0", "1", "3", "3", "0", "1", "1")
  q <- c("0", "1", "1", "3", "3", "0", "0", "3", "1", "1", "1", "3")

  # Grade 2 was never scored. Kept on the scale, 1-against-3 is a two-grade
  # miss; guessed away, it becomes a one-grade miss and kappa rises.
  kept <- weighted_kappa(p, q, levels = c("0", "1", "2", "3"))$kappa
  guessed <- weighted_kappa(p, q, levels = c("0", "1", "3"))$kappa
  expect_gt(guessed, kept)

  # Grades beyond the ends change nothing, exactly: the weights scale
  # uniformly, so the ratio is untouched.
  expect_equal(weighted_kappa(p, q, levels = as.character(0:6))$kappa, kept)
})

test_that("the quadratically weighted kappa and ICC(2,1) agree, as Fleiss & Cohen showed", {
  set.seed(7)
  lv <- as.character(0:4)
  a <- sample(lv, 400L, TRUE, prob = c(.4, .25, .2, .1, .05))
  b <- ifelse(stats::runif(400L) < 0.7, a, sample(lv, 400L, TRUE))
  wk <- weighted_kappa(a, b, levels = lv, weights = "quadratic")$kappa
  ic <- icc(cbind(as.numeric(a), as.numeric(b)), "twoway", "agreement", "single")$icc
  expect_equal(wk, ic, tolerance = 0.01)
})

test_that("a weight matrix has to match the scale", {
  expect_error(
    weighted_kappa(c("a", "b"), c("a", "b"), levels = c("a", "b", "c"),
                   weights = matrix(1, nrow = 2L, ncol = 2L)),
    "3 by 3"
  )
})

# ---------------------------------------------------------------------------

test_that("Fleiss's kappa is the pooled-marginal statistic, not Cohen's", {
  # On two columns it is Scott's pi: expected agreement comes from the pooled
  # marginal rather than from each examiner's own, so it is NOT a cross-check
  # of cohen_kappa() and the two differ whenever the marginals do.
  x <- c("a", "b", "a", "a", "b", "b", "a", "b", "a", "a")
  y <- c("a", "b", "b", "a", "b", "a", "a", "b", "a", "b")
  fk <- fleiss_kappa(cbind(x, y), levels = c("a", "b"))
  ck <- cohen_kappa(x, y, levels = c("a", "b"))
  expect_false(isTRUE(all.equal(fk$kappa, ck$kappa)))
  expect_equal(fk$raters, 2L)
})

test_that("Fleiss's kappa is 1 when every examiner scores every subject alike", {
  scores <- cbind(
    c("sound", "caries", "filled", "sound"),
    c("sound", "caries", "filled", "sound"),
    c("sound", "caries", "filled", "sound")
  )
  fk <- fleiss_kappa(scores, levels = c("sound", "caries", "filled"))
  expect_equal(fk$kappa, 1)
  expect_equal(fk$n, 4L)
  expect_equal(names(fk$by_category), c("sound", "caries", "filled"))
})

test_that("Fleiss's kappa reports no confidence interval, because its standard error is a null one", {
  scores <- cbind(
    c("sound", "caries", "caries", "sound", "filled", "caries"),
    c("sound", "caries", "filled", "sound", "filled", "caries"),
    c("sound", "filled", "caries", "sound", "filled", "caries")
  )
  fk <- fleiss_kappa(scores, levels = c("sound", "caries", "filled"))
  expect_true(all(c("se", "statistic", "p_value") %in% names(fk)))
  expect_false(any(c("conf_low", "conf_high") %in% names(fk)))
})

test_that("Fleiss's kappa needs a subject every examiner scored", {
  expect_error(
    fleiss_kappa(cbind(c("a", NA), c(NA, "b"))),
    "scored by every examiner"
  )
  expect_error(fleiss_kappa(c("a", "b")), "one column per examination")
})

# ---------------------------------------------------------------------------

test_that("the limits of agreement are the bias and the spread, in millimetres", {
  old <- c(3, 4, 5, 6, 4, 3, 7, 5, 4, 6)
  new <- c(3, 5, 5, 7, 4, 4, 8, 5, 5, 6)
  d <- new - old
  ba <- bland_altman(new, old)
  expect_equal(ba$bias, mean(d))
  expect_equal(ba$sd_diff, stats::sd(d))
  expect_equal(ba$limit_low, mean(d) - 1.96 * stats::sd(d))
  expect_equal(ba$limit_high, mean(d) + 1.96 * stats::sd(d))
  expect_equal(ba$n, 10L)
})

test_that("two probes that always differ by 2 mm correlate perfectly and agree not at all", {
  pd <- c(2, 3, 4, 5, 3, 6, 4, 2, 5, 3)
  # Zero spread leaves the proportional-bias regression nothing to fit; R says
  # so, and the limits are what is under test.
  ba <- suppressWarnings(bland_altman(pd + 2, pd))
  expect_equal(stats::cor(pd + 2, pd), 1)
  expect_equal(ba$bias, 2)
  expect_equal(ba$sd_diff, 0)
  expect_equal(ba$limit_low, 2)
  expect_equal(ba$limit_high, 2)
})

test_that("a disagreement that grows with the measurement is reported as proportional", {
  set.seed(11)
  deep <- seq(1, 10, length.out = 60L)
  noisy <- deep + stats::rnorm(60L, sd = deep / 5)
  expect_lt(bland_altman(noisy, deep)$proportional$p_value, 0.05)

  flat <- deep + stats::rnorm(60L, sd = 0.3)
  expect_gt(bland_altman(flat, deep)$proportional$p_value, 0.05)
})

test_that("the limits widen with the confidence level but the limits themselves do not move", {
  old <- c(3, 4, 5, 6, 4, 3, 7, 5, 4, 6)
  new <- c(3, 5, 5, 7, 4, 4, 8, 5, 5, 6)
  narrow <- bland_altman(new, old, conf_level = 0.90)
  wide <- bland_altman(new, old, conf_level = 0.99)
  expect_equal(narrow$limit_low, wide$limit_low)
  expect_lt(wide$limit_low_conf_low, narrow$limit_low_conf_low)
  expect_lt(narrow$bias_conf_low, narrow$bias)
})

test_that("limits of agreement refuse categories and a single subject", {
  expect_error(bland_altman(c("a", "b"), c("a", "b")), "must be numeric")
  expect_error(bland_altman(1, 2), "at least two subjects")
  expect_error(bland_altman(c(1, 2), c(1, 2), conf_level = 1), "between 0 and 1")
  expect_error(bland_altman(c(1, 2), c(1, 2), limit_sd = 0), "positive")
})

# ---------------------------------------------------------------------------
# The standard errors, checked against something that does not share their
# derivation. A wrong variance never changes an estimate and never fails a
# test about an estimate: it just widens every interval, plausibly. The first
# implementation here was out by exactly 1 / (1 - pe) and nothing above caught
# it.

test_that("the kappa standard errors match a bootstrap of the same data", {
  set.seed(3)
  lv <- as.character(0:3)
  n <- 250L
  a <- sample(lv, n, TRUE, prob = c(.45, .3, .15, .1))
  b <- ifelse(stats::runif(n) < 0.65, a, sample(lv, n, TRUE))

  boot_se <- function(f) {
    stats::sd(replicate(800L, {
      i <- sample(n, replace = TRUE)
      f(a[i], b[i])
    }))
  }

  expect_equal(
    cohen_kappa(a, b, levels = lv)$se,
    boot_se(function(x, y) cohen_kappa(x, y, levels = lv)$kappa),
    tolerance = 0.1
  )
  expect_equal(
    weighted_kappa(a, b, levels = lv, weights = "quadratic")$se,
    boot_se(function(x, y) weighted_kappa(x, y, levels = lv, weights = "quadratic")$kappa),
    tolerance = 0.1
  )
  expect_equal(
    weighted_kappa(a, b, levels = lv, weights = "linear")$se,
    boot_se(function(x, y) weighted_kappa(x, y, levels = lv, weights = "linear")$kappa),
    tolerance = 0.1
  )
})

test_that("Fleiss's null standard error is right for known marginals, and conservative for estimated ones", {
  set.seed(5)
  lv <- as.character(0:3)
  pj <- c(.45, .3, .15, .1)
  pe <- sum(pj^2)
  n <- 250L
  m <- 4L

  draw <- function() matrix(sample(lv, n * m, TRUE, prob = pj), nrow = n)

  # Under the null the formula assumes the proportions are known, so compute
  # kappa against the known expected agreement to check it on its own terms.
  kappa_known_pe <- function(r) {
    counts <- t(apply(r, 1L, function(x) tabulate(match(x, lv), nbins = length(lv))))
    p_bar <- mean((rowSums(counts^2) - m) / (m * (m - 1L)))
    (p_bar - pe) / (1 - pe)
  }
  simulated <- stats::sd(replicate(1200L, kappa_known_pe(draw())))
  expect_equal(fleiss_kappa(draw(), levels = lv)$se, simulated, tolerance = 0.08)

  # With the proportions estimated from the same data -- which is what the
  # function actually does -- the statistic is less variable, so the reported
  # standard error is too large and the test errs towards caution.
  estimated <- stats::sd(replicate(1200L, fleiss_kappa(draw(), levels = lv)$kappa))
  expect_gt(fleiss_kappa(draw(), levels = lv)$se, estimated * 1.1)
})
