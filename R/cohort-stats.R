# Population-level summaries, and the two places a dental cohort breaks the
# default statistics.
#
#   * A prevalence of 0 out of 40 is not a prevalence of 0 with no uncertainty.
#     A Wald interval around a proportion collapses to zero width at p = 0 and
#     p = 1, and a tooth position nobody had decay on is the commonest single
#     result in a caries survey. The interval here is the exact one
#     (Clopper-Pearson), which has a width there.
#
#   * A population's DMFT is not Poisson. Caries concentrates in a minority, so
#     the distribution carries far more zeros than its own mean implies and a
#     variance several times its mean. Reporting a mean with a t interval and
#     comparing two groups with a Poisson model is the canonical mistake in
#     caries epidemiology, and the diagnostics for it are here rather than in a
#     vignette nobody reads.

#' The exact (Clopper-Pearson) confidence interval for a proportion
#'
#' Inverted from the beta distribution, which is the same interval
#' `stats::binom.test()` reports and is checked against it in the tests. Used
#' rather than the Wald interval because that one has zero width at `k = 0` and
#' `k = n`, which is where a dental prevalence most often lands.
#'
#' @param k The number of positives.
#' @param n The number examined.
#' @param conf_level The confidence level.
#' @return A length-2 numeric: the lower and upper bound. `c(NA, NA)` when
#'   `n` is 0, because nothing was examined.
#' @noRd
exact_binomial_ci <- function(k, n, conf_level = 0.95) {
  if (n == 0L) {
    return(c(NA_real_, NA_real_))
  }
  alpha <- 1 - conf_level
  c(
    if (k == 0L) 0 else stats::qbeta(alpha / 2, k, n - k + 1L),
    if (k == n) 1 else stats::qbeta(1 - alpha / 2, k + 1L, n - k)
  )
}

#' How a population's caries experience is distributed
#'
#' A population mean DMFT answers almost nothing on its own. Caries concentrates
#' in a minority, so the distribution is skewed, carries far more zeros than its
#' mean implies, and has a variance several times that mean -- and every default
#' in R for counts assumes none of that is true. This reports the shape, so the
#' choice of model is made from the data rather than from habit.
#'
#' Takes DMFT values, not charts, for the same reason [sic_index()] does: this
#' is a property of a population.
#'
#' @section What the Poisson test does and does not say:
#' `poisson_p_value` is van den Broek's (1995) score test. It is routinely
#' described as a test for zero inflation and it is not one: on purely
#' overdispersed data with no structural zeros at all -- a negative binomial --
#' it rejects essentially always, because overdispersion by itself produces
#' excess zeros. The package's own tests demonstrate this.
#'
#' So read a rejection as **"a Poisson does not describe this"** and then use
#' `dispersion` to say what to do about it:
#'
#' * `dispersion` near 1 with excess zeros -- a genuine two-population story:
#'   a caries-free group and an affected group. A zero-inflated model.
#' * `dispersion` well above 1 -- overdispersion alone can account for the
#'   zeros. Try a negative binomial first; a zero-inflated Poisson fitted here
#'   will attribute to structural zeros what is really a long tail.
#'
#' Distinguishing the two properly needs both models fitted and compared, which
#' this function does not do: it says which one to reach for.
#'
#' @section Why the mean still gets an interval:
#' The interval on the mean is the ordinary t interval, which is about the mean
#' and not about the distribution, and holds by the central limit theorem
#' whatever the shape. It is still poor for a small sample with most of its mass
#' at zero, where the sampling distribution of the mean has not yet become
#' symmetric. With fewer than about thirty individuals, prefer the whole
#' distribution in `counts` to any one number from it.
#'
#' @param dmft_values The DMFT of each individual, as a numeric vector. `NA` is
#'   a mouth with nothing assessable and is removed first, with the number kept
#'   reported as `n`. Values need not be whole numbers, but a count test on
#'   fractional data is meaningless, so the Poisson diagnostics are `NA` unless
#'   they are.
#' @param conf_level The confidence level for the intervals.
#'
#' @return A list with:
#'   `counts`, a data frame of each observed value and how many individuals had
#'   it; `n`, `mean`, `mean_conf_low`, `mean_conf_high`, `median`, `sd` and
#'   `variance`; `dispersion`, the variance-to-mean ratio, 1 for a Poisson;
#'   `zeros` and `zeros_proportion` with `zeros_conf_low` and `zeros_conf_high`
#'   (exact); `zeros_poisson`, the proportion a Poisson of the same mean
#'   implies; `zeros_excess`, the difference; `poisson_statistic`,
#'   `poisson_p_value` and `zeros_direction`; and `sic`, the Significant Caries
#'   Index of the same values.
#'
#' @references
#' van den Broek J (1995). A score test for zero inflation in a Poisson
#' distribution. *Biometrics* 51(2), 738-743. \doi{10.2307/2532959}
#'
#' Bratthall D (2000). Introducing the Significant Caries Index together with a
#' proposal for a new global oral health goal for 12-year-olds. *International
#' Dental Journal* 50(6), 378-384. \doi{10.1111/j.1875-595X.2000.tb00572.x}
#'
#' @examples
#' # Most of the population caries-free, the burden in a minority: the shape
#' # every modern caries survey finds, and the one a Poisson cannot produce.
#' population <- c(rep(0, 60), rep(1, 8), 2, 2, 3, 4, 5, 7, 8, 9, 11, 14)
#' shape <- dmft_distribution(population)
#'
#' round(c(mean = shape$mean, dispersion = shape$dispersion), 2)
#' round(c(observed = shape$zeros_proportion, poisson = shape$zeros_poisson), 3)
#' shape$zeros_direction
#'
#' @seealso [sic_index()] for the burden in the worst third, [dmft()] for one
#'   mouth, and [odontogram_model()] for comparing groups without pretending
#'   teeth are independent.
#' @export
dmft_distribution <- function(dmft_values, conf_level = 0.95) {
  if (!is.numeric(dmft_values)) {
    stop("`dmft_values` must be a numeric vector of DMFT values.", call. = FALSE)
  }
  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      is.na(conf_level) || conf_level <= 0 || conf_level >= 1) {
    stop("`conf_level` must be a single number strictly between 0 and 1.", call. = FALSE)
  }
  values <- dmft_values[!is.na(dmft_values)]
  n <- length(values)
  if (n == 0L) {
    stop(
      "no individual had an assessable mouth, so the population has no distribution.",
      call. = FALSE
    )
  }
  if (any(values < 0)) {
    stop("a DMFT cannot be negative.", call. = FALSE)
  }

  tabulated <- table(values)
  counts <- data.frame(
    dmft = as.numeric(names(tabulated)),
    people = as.integer(tabulated),
    row.names = NULL, stringsAsFactors = FALSE
  )

  mean_value <- mean(values)
  variance <- if (n > 1L) stats::var(values) else NA_real_
  zeros <- sum(values == 0)
  zeros_ci <- exact_binomial_ci(zeros, n, conf_level)

  if (n > 1L) {
    tq <- stats::qt(1 - (1 - conf_level) / 2, n - 1L)
    se <- sqrt(variance / n)
    mean_low <- mean_value - tq * se
    mean_high <- mean_value + tq * se
  } else {
    mean_low <- NA_real_
    mean_high <- NA_real_
  }

  whole <- all(abs(values - round(values)) < .Machine$double.eps^0.5)
  poisson_zeros <- exp(-mean_value)
  statistic <- NA_real_
  p_value <- NA_real_
  if (whole && mean_value > 0) {
    # van den Broek (1995), with no covariates: the observed zero count against
    # the count a Poisson of the same mean implies, scaled by its variance.
    denominator <- n * poisson_zeros * (1 - poisson_zeros) -
      n * mean_value * poisson_zeros^2
    if (is.finite(denominator) && denominator > 0) {
      statistic <- (zeros - n * poisson_zeros)^2 / denominator
      p_value <- stats::pchisq(statistic, df = 1L, lower.tail = FALSE)
    }
  }

  excess <- zeros / n - poisson_zeros
  direction <- if (is.na(p_value) || p_value >= (1 - conf_level)) {
    "none"
  } else if (excess > 0) {
    "excess"
  } else {
    "deficit"
  }

  list(
    counts = counts,
    n = n,
    mean = mean_value,
    mean_conf_low = mean_low,
    mean_conf_high = mean_high,
    median = stats::median(values),
    sd = if (n > 1L) stats::sd(values) else NA_real_,
    variance = variance,
    dispersion = if (is.na(variance) || mean_value == 0) NA_real_ else variance / mean_value,
    zeros = zeros,
    zeros_proportion = zeros / n,
    zeros_conf_low = zeros_ci[[1L]],
    zeros_conf_high = zeros_ci[[2L]],
    zeros_poisson = poisson_zeros,
    zeros_excess = excess,
    poisson_statistic = statistic,
    poisson_df = 1L,
    poisson_p_value = p_value,
    zeros_direction = direction,
    sic = sic_index(values),
    conf_level = conf_level
  )
}
