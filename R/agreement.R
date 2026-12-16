# Examiner calibration.
#
# WHO survey methodology requires an examiner to be calibrated before a survey
# and re-checked during it, and the statistics it requires are the ones in this
# file. They are deliberately plain: each takes the scores themselves, not a
# chart, so that a duplicate-examination dataset recorded on paper reaches them
# as readily as one read from a payload. `calibrate_examiners()` is the layer
# that pairs two charts and feeds them here.
#
# Two choices in here are worth stating, because both are places where a
# convenient default would quietly invent a measurement:
#
#   * A weighted kappa needs an ORDERED scale with equal-interval steps, and the
#     contract does not publish which of its enums are ordered. `axes.json`
#     declares `kind` as `enum`, `set`, `boolean` or `restoration` for every
#     axis, and lists each axis's values in a fixed order -- but that order is
#     the engine's presentation order, and it exists just as much for
#     `restorationMaterial`, which is purely nominal, as for `mobility`, which
#     is graded. So `weighted_kappa()` takes the ordered scale as an argument
#     and has no default: weighting a nominal axis by its list position turns a
#     vocabulary into a ruler.
#
#   * The scale must be the WHOLE scale, not the values two examiners happened
#     to use. The weights depend on the number of levels, so letting the
#     observed data define the scale changes the statistic -- and always in the
#     flattering direction, because a scale missing its extremes makes the
#     remaining steps look larger relative to it.

# ---------------------------------------------------------------------------
# Internals
# ---------------------------------------------------------------------------

#' Validate a pair of rating vectors and cross-tabulate them
#'
#' @param x,y Ratings by two examiners, in the same subject order.
#' @param levels The full category set, or `NULL` to take the observed union.
#' @param what A label for error messages.
#' @return A list of `table` (a square contingency table), `levels` and `n`.
#' @noRd
agreement_pair <- function(x, y, levels = NULL, what = "x` and `y") {
  if (length(x) != length(y)) {
    stop(
      sprintf(
        "`%s` must be the same length: got %d and %d. They are two examiners' scores for the SAME subjects, in the same order.",
        what, length(x), length(y)
      ),
      call. = FALSE
    )
  }
  if (is.factor(x) && is.factor(y) && is.null(levels) && !identical(levels(x), levels(y))) {
    stop(
      "`x` and `y` are factors with different levels. Pass `levels` to state the scale both were scored on.",
      call. = FALSE
    )
  }
  if (is.null(levels)) {
    levels <- if (is.factor(x)) levels(x) else sort(unique(c(as.character(x), as.character(y))))
  }
  levels <- as.character(levels)
  if (anyDuplicated(levels)) {
    stop("`levels` must not repeat a category.", call. = FALSE)
  }
  if (length(levels) < 2L) {
    stop(
      "A scale needs at least two categories; agreement on a one-category scale is not defined.",
      call. = FALSE
    )
  }

  xs <- as.character(x)
  ys <- as.character(y)
  keep <- !is.na(xs) & !is.na(ys)
  unknown <- setdiff(stats::na.omit(c(xs, ys)), levels)
  if (length(unknown) > 0L) {
    stop(
      sprintf(
        "scored %s, which %s not on the scale. A score off the scale is a data error, not a disagreement.",
        paste(sprintf("`%s`", sort(unknown)), collapse = ", "),
        if (length(unknown) == 1L) "is" else "are"
      ),
      call. = FALSE
    )
  }
  if (!any(keep)) {
    stop(
      "no subject was scored by both examiners, so there is nothing to agree about.",
      call. = FALSE
    )
  }

  tab <- table(
    factor(xs[keep], levels = levels),
    factor(ys[keep], levels = levels)
  )
  list(table = unclass(tab), levels = levels, n = sum(keep))
}

#' The agreement weights of an ordered scale
#'
#' Agreement weights: 1 on the diagonal, falling away from it. `kappa` is then
#' `(observed - expected) / (1 - expected)` on the weighted agreement, which
#' reduces to the unweighted kappa when the weights are the identity.
#'
#' @param k The number of categories.
#' @param weights `"linear"` (Cicchetti & Allison) or `"quadratic"` (Fleiss &
#'   Cohen), or a `k` by `k` numeric matrix of agreement weights.
#' @return A `k` by `k` matrix of agreement weights.
#' @noRd
kappa_weight_matrix <- function(k, weights) {
  if (is.matrix(weights)) {
    if (!is.numeric(weights) || !identical(dim(weights), c(k, k))) {
      stop(
        sprintf("a weight matrix must be numeric and %d by %d, to match the scale.", k, k),
        call. = FALSE
      )
    }
    if (anyNA(weights)) {
      stop("a weight matrix must not contain `NA`.", call. = FALSE)
    }
    return(weights)
  }
  weights <- match.arg(weights, c("linear", "quadratic", "unweighted"))
  i <- matrix(seq_len(k), nrow = k, ncol = k)
  j <- t(i)
  d <- abs(i - j)
  switch(weights,
    unweighted = diag(k),
    linear = 1 - d / (k - 1L),
    quadratic = 1 - (d / (k - 1L))^2
  )
}

#' The variance of a weighted kappa under the alternative
#'
#' Fleiss, Cohen & Everitt (1969), written for agreement weights and in terms
#' of kappa itself. The unweighted case is this formula with the identity
#' weight matrix, so both kappas share it rather than carrying two derivations.
#'
#' The form matters: writing the bracket with the observed agreement in place
#' of kappa needs a `(1 - pe)^4` divisor rather than `(1 - pe)^2`, and getting
#' that wrong inflates every standard error by exactly `1 / (1 - pe)` -- which
#' looks plausible, never changes the estimate, and widens every interval. The
#' test suite checks these standard errors against a bootstrap for that reason.
#'
#' @param p The contingency table as proportions.
#' @param w The agreement weight matrix.
#' @param po,pe Observed and expected weighted agreement.
#' @param n The number of subjects.
#' @return The sampling variance of kappa.
#' @noRd
kappa_variance <- function(p, w, po, pe, n) {
  row_p <- rowSums(p)
  col_p <- colSums(p)
  # Row and column weight means, each taken against the OTHER examiner's
  # marginal.
  wi <- as.vector(w %*% col_p)
  wj <- as.vector(crossprod(w, row_p))
  k <- (po - pe) / (1 - pe)
  term <- outer(wi, wj, "+")
  inner <- sum(p * (w - term * (1 - k))^2) - (k - pe * (1 - k))^2
  inner / (n * (1 - pe)^2)
}

#' A kappa, its standard error and its interval, from a table and weights
#'
#' @param pair The result of `agreement_pair()`.
#' @param w The agreement weight matrix.
#' @param conf_level The confidence level.
#' @return The list every kappa in this file returns.
#' @noRd
kappa_from_table <- function(pair, w, conf_level) {
  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      is.na(conf_level) || conf_level <= 0 || conf_level >= 1) {
    stop("`conf_level` must be a single number strictly between 0 and 1.", call. = FALSE)
  }
  n <- pair$n
  p <- pair$table / n
  po <- sum(p * w)
  pe <- sum(outer(rowSums(p), colSums(p)) * w)
  if (isTRUE(all.equal(pe, 1))) {
    stop(
      "expected agreement is 1, so kappa is not defined: every subject fell in one category and there was nothing to agree about.",
      call. = FALSE
    )
  }
  k <- (po - pe) / (1 - pe)
  var_k <- kappa_variance(p, w, po, pe, n)
  se <- if (is.na(var_k) || var_k < 0) NA_real_ else sqrt(var_k)
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  list(
    kappa = k,
    se = se,
    conf_low = k - z * se,
    conf_high = k + z * se,
    conf_level = conf_level,
    observed = po,
    expected = pe,
    n = n,
    levels = pair$levels,
    table = pair$table
  )
}

# ---------------------------------------------------------------------------
# Two examiners, a nominal scale
# ---------------------------------------------------------------------------

#' Cohen's kappa for two examiners
#'
#' Chance-corrected agreement between two examiners who scored the same
#' subjects on the same nominal scale. Use it for an axis whose values have no
#' order -- a restoration material, a prosthesis type, a pulpal diagnosis -- and
#' [weighted_kappa()] for a graded one.
#'
#' @section Why the scale is an argument:
#' Categories neither examiner used still belong to the scale. They do not move
#' this statistic -- an unused category contributes nothing to either the
#' observed or the expected agreement -- but stating the scale makes a score off
#' it an error instead of a silent new category, and it is the same argument
#' [weighted_kappa()] genuinely depends on. Passing it here keeps one habit
#' rather than two.
#'
#' @section What a subject is:
#' A subject is one thing both examiners scored: a tooth, a surface, a probing
#' site, or a whole mouth. Teeth are nested in mouths, so a kappa over teeth
#' treats clustered observations as independent and its confidence interval is
#' narrower than the data earn. That is the universal practice in calibration
#' studies and it is what WHO methodology describes, but it is an approximation:
#' a calibration statistic describes the examiners, and a comparison BETWEEN
#' groups of patients needs the nesting modelled rather than ignored.
#'
#' @param x,y The two examiners' scores, in the same subject order. A subject
#'   either examiner left `NA` is dropped, and the number kept is reported as
#'   `n`.
#' @param levels The scale both examiners scored on, in any order. Defaults to
#'   the values observed, which is only safe when the data contain every
#'   category.
#' @param conf_level The confidence level for the interval.
#'
#' @return A list with `kappa`, its `se`, `conf_low`, `conf_high` and
#'   `conf_level`, the `observed` and `expected` agreement, `n`, the `levels`
#'   used and the contingency `table`.
#'
#' @references
#' Cohen J (1960). A coefficient of agreement for nominal scales.
#' *Educational and Psychological Measurement* 20(1), 37-46.
#' \doi{10.1177/001316446002000104}
#'
#' Fleiss JL, Cohen J, Everitt BS (1969). Large sample standard errors of kappa
#' and weighted kappa. *Psychological Bulletin* 72(5), 323-327.
#' \doi{10.1037/h0028106}
#'
#' @examples
#' a <- c("sound", "caries", "caries", "filled", "sound", "caries")
#' b <- c("sound", "caries", "filled", "filled", "sound", "caries")
#' cohen_kappa(a, b, levels = c("sound", "caries", "filled"))$kappa
#'
#' @seealso [weighted_kappa()] for a graded scale, [fleiss_kappa()] for more
#'   than two examiners, [calibrate_examiners()] to take the scores from charts.
#' @export
cohen_kappa <- function(x, y, levels = NULL, conf_level = 0.95) {
  pair <- agreement_pair(x, y, levels)
  kappa_from_table(pair, diag(length(pair$levels)), conf_level)
}

# ---------------------------------------------------------------------------
# Two examiners, an ordered scale
# ---------------------------------------------------------------------------

#' Weighted kappa for two examiners on a graded scale
#'
#' Chance-corrected agreement that counts a near miss as partial agreement.
#' Scoring mobility grade 1 where the other examiner scored grade 2 is a
#' smaller error than scoring grade 0 where they scored grade 3, and an
#' unweighted kappa calls both simply "a disagreement".
#'
#' @section The scale is required, and that is deliberate:
#' `levels` has no default. Weighting turns the positions on a scale into
#' distances, which asserts both that the categories are ORDERED and that the
#' steps between them are equal -- and the published contract states neither.
#' `axes.json` lists every enum's values in a fixed order, but that order is the
#' engine's presentation order and exists just as much for `restorationMaterial`
#' as for `mobility`. Nothing in the contract separates the graded axes from the
#' nominal ones, so this function will not guess: state the order, or use
#' [cohen_kappa()].
#'
#' The scale must also be the whole scale rather than the grades that happened
#' to be used -- though not for the reason it first appears. Adding or removing
#' grades at the ENDS of the scale changes nothing at all: the linear and
#' quadratic weights scale uniformly with the number of levels, so the ratio
#' kappa is built from is identical, exactly and not approximately. What does
#' change the statistic is a grade missing from the MIDDLE. If grade 2 of a 0-3
#' scale went unscored in a small calibration sample and the scale is read off
#' the data, a 1-against-3 disagreement becomes a one-grade miss instead of a
#' two-grade one and the kappa comes back higher than it should be. Stating the
#' scale is how a grade nobody happened to use stays on it.
#'
#' @section Which weights:
#' Quadratic weights are the default and the convention in dental calibration.
#' They are also what makes weighted kappa comparable with an intraclass
#' correlation: on the same data the quadratically weighted kappa and
#' `icc(model = "twoway", type = "agreement")` coincide as the subject count
#' grows (Fleiss & Cohen 1973). Linear weights (Cicchetti & Allison 1971)
#' penalise a two-grade miss exactly twice as much as a one-grade miss; the
#' quadratic ones penalise it four times as much.
#'
#' @param x,y The two examiners' scores, in the same subject order.
#' @param levels The ordered scale, from the lowest grade to the highest.
#'   Required.
#' @param weights `"quadratic"`, `"linear"`, or a square numeric matrix of
#'   agreement weights -- 1 for complete agreement, 0 for none -- with one row
#'   and column per level, in `levels` order.
#' @param conf_level The confidence level for the interval.
#'
#' @return The same list [cohen_kappa()] returns, with `weights` added: the
#'   matrix actually used.
#'
#' @references
#' Cohen J (1968). Weighted kappa: nominal scale agreement with provision for
#' scaled disagreement or partial credit. *Psychological Bulletin* 70(4),
#' 213-220. \doi{10.1037/h0026256}
#'
#' Cicchetti DV, Allison T (1971). A new procedure for assessing reliability of
#' scoring EEG sleep recordings. *American Journal of EEG Technology* 11(3),
#' 101-110. \doi{10.1080/00029238.1971.11080840}
#'
#' Fleiss JL, Cohen J (1973). The equivalence of weighted kappa and the
#' intraclass correlation coefficient as measures of reliability.
#' *Educational and Psychological Measurement* 33(3), 613-619.
#' \doi{10.1177/001316447303300309}
#'
#' @examples
#' grades <- c("m0", "m1", "m2", "m3")
#' a <- c("m0", "m1", "m1", "m2", "m0", "m3", "m1", "m0")
#' b <- c("m0", "m1", "m2", "m2", "m1", "m3", "m0", "m0")
#'
#' # A near miss counts as partial agreement, so this exceeds the unweighted one:
#' weighted_kappa(a, b, levels = grades)$kappa
#' cohen_kappa(a, b, levels = grades)$kappa
#'
#' @seealso [cohen_kappa()] for a nominal scale, [icc()] for measurements in
#'   millimetres.
#' @export
weighted_kappa <- function(x, y, levels, weights = c("quadratic", "linear"),
                           conf_level = 0.95) {
  if (missing(levels) || is.null(levels)) {
    stop(
      paste0(
        "`levels` is required: a weighted kappa needs the ordered scale, lowest grade first.\n",
        "The specification publishes each axis's values in a fixed order, but that is the engine's\n",
        "presentation order and it does not say which axes are graded, so this cannot be inferred.\n",
        "Use `cohen_kappa()` if the scale has no order."
      ),
      call. = FALSE
    )
  }
  if (!is.matrix(weights)) weights <- match.arg(weights)
  pair <- agreement_pair(x, y, levels)
  w <- kappa_weight_matrix(length(pair$levels), weights)
  out <- kappa_from_table(pair, w, conf_level)
  out$weights <- w
  out
}

# ---------------------------------------------------------------------------
# More than two examiners
# ---------------------------------------------------------------------------

#' Fleiss's kappa for several examiners
#'
#' Chance-corrected agreement among three or more examiners. Unlike Cohen's
#' kappa it does not require the same examiners to have scored every subject --
#' only the same NUMBER of them -- which is what a survey's calibration exercise
#' usually produces.
#'
#' @section Why there is no confidence interval:
#' `se` and `p_value` here test the null hypothesis that agreement is no better
#' than chance, and the standard error they come from (Fleiss, Nee & Landis
#' 1979) is derived UNDER that null. Adding or subtracting it from the estimate
#' would produce an interval that is only valid where kappa is 0, which is the
#' one place nobody needs an interval. An interval for a non-zero Fleiss kappa
#' needs a bootstrap, which this function leaves to the caller rather than
#' reporting a number that looks like a confidence interval and is not one.
#'
#' @section The test is conservative, and by how much:
#' That null standard error treats the category proportions as KNOWN. In
#' practice they are estimated from the same data, which couples the two halves
#' of kappa's numerator and makes the statistic less variable than the formula
#' says -- so `p_value` is too large rather than too small. The gap grows with
#' the number of examiners: with four categories and proportions
#' `c(.45, .3, .15, .1)` the reported standard error is about 1.2 times the
#' truth for three examiners and about 1.4 times for six. The test therefore
#' errs towards failing to declare agreement that is really there, which is the
#' safe direction for a calibration exercise and the wrong one for claiming an
#' examiner needs retraining.
#'
#' @section What this measures:
#' Fleiss's kappa measures agreement among INTERCHANGEABLE examiners: it pools
#' the raters and asks how often any two of them agree, so it cannot say that
#' examiner 2 reads consistently high. For two examiners it is Scott's pi rather
#' than Cohen's kappa -- it computes expected agreement from the pooled
#' marginal, not from each examiner's own -- so the two differ whenever the
#' examiners' marginals differ, and `fleiss_kappa()` on a two-column matrix is
#' not a check of `cohen_kappa()`.
#'
#' @param ratings A matrix or data frame with one row per subject and one
#'   column per examination, holding the scores. Rows with any `NA` are
#'   dropped.
#' @param levels The scale scored on. Defaults to the values observed.
#' @param conf_level Retained for symmetry with the other functions and used
#'   only for the two-sided `p_value`'s tail convention. No interval is
#'   returned; see above.
#'
#' @return A list with `kappa`, the null `se`, `p_value`, the per-category
#'   kappas in `by_category`, `observed` and `expected` agreement, `n`
#'   (subjects), `raters` and the `levels` used.
#'
#' @references
#' Fleiss JL (1971). Measuring nominal scale agreement among many raters.
#' *Psychological Bulletin* 76(5), 378-382. \doi{10.1037/h0031619}
#'
#' Fleiss JL, Nee JCM, Landis JR (1979). Large sample variance of kappa in the
#' case of different sets of raters. *Psychological Bulletin* 86(5), 974-977.
#' \doi{10.1037/0033-2909.86.5.974}
#'
#' @examples
#' scores <- cbind(
#'   c("sound", "caries", "caries", "sound", "filled", "caries"),
#'   c("sound", "caries", "filled", "sound", "filled", "caries"),
#'   c("sound", "filled", "caries", "sound", "filled", "caries")
#' )
#' fleiss_kappa(scores, levels = c("sound", "caries", "filled"))$kappa
#'
#' @seealso [cohen_kappa()] for exactly two examiners.
#' @export
fleiss_kappa <- function(ratings, levels = NULL, conf_level = 0.95) {
  if (is.data.frame(ratings)) ratings <- as.matrix(ratings)
  if (!is.matrix(ratings) || ncol(ratings) < 2L) {
    stop(
      "`ratings` must be a matrix or data frame with one row per subject and one column per examination.",
      call. = FALSE
    )
  }
  ratings <- matrix(as.character(ratings), nrow = nrow(ratings))
  complete <- !apply(is.na(ratings), 1L, any)
  if (!any(complete)) {
    stop("no subject was scored by every examiner, so there is nothing to agree about.", call. = FALSE)
  }
  ratings <- ratings[complete, , drop = FALSE]

  if (is.null(levels)) levels <- sort(unique(as.vector(ratings)))
  levels <- as.character(levels)
  if (anyDuplicated(levels)) stop("`levels` must not repeat a category.", call. = FALSE)
  if (length(levels) < 2L) {
    stop("A scale needs at least two categories.", call. = FALSE)
  }
  unknown <- setdiff(as.vector(ratings), levels)
  if (length(unknown) > 0L) {
    stop(
      sprintf(
        "scored %s, which %s not on the scale.",
        paste(sprintf("`%s`", sort(unknown)), collapse = ", "),
        if (length(unknown) == 1L) "is" else "are"
      ),
      call. = FALSE
    )
  }

  n <- nrow(ratings)
  m <- ncol(ratings)
  # Counts: subject by category.
  counts <- t(apply(ratings, 1L, function(r) tabulate(match(r, levels), nbins = length(levels))))
  if (length(levels) == 1L) counts <- matrix(counts, ncol = 1L)

  p_j <- colSums(counts) / (n * m)
  P_i <- (rowSums(counts^2) - m) / (m * (m - 1L))
  P_bar <- mean(P_i)
  P_e <- sum(p_j^2)
  if (isTRUE(all.equal(P_e, 1))) {
    stop(
      "expected agreement is 1, so kappa is not defined: every examiner scored every subject in one category.",
      call. = FALSE
    )
  }
  kappa <- (P_bar - P_e) / (1 - P_e)

  # Fleiss, Nee & Landis (1979), eq. for the null standard error.
  se <- sqrt(2 * (P_e - (2 * m - 3) * P_e^2 + 2 * (m - 2) * sum(p_j^3))) /
    ((1 - P_e) * sqrt(n * m * (m - 1L)))
  z <- kappa / se
  p_value <- 2 * stats::pnorm(-abs(z))

  # Per-category kappa (Fleiss 1971): how well one category is distinguished
  # from all the others pooled.
  by_category <- vapply(seq_along(levels), function(j) {
    pj <- p_j[[j]]
    if (isTRUE(all.equal(pj, 0)) || isTRUE(all.equal(pj, 1))) return(NA_real_)
    1 - sum(counts[, j] * (m - counts[, j])) / (n * m * (m - 1L) * pj * (1 - pj))
  }, numeric(1))

  list(
    kappa = kappa,
    se = se,
    statistic = z,
    p_value = p_value,
    by_category = stats::setNames(by_category, levels),
    observed = P_bar,
    expected = P_e,
    n = n,
    raters = m,
    levels = levels,
    conf_level = conf_level
  )
}

# ---------------------------------------------------------------------------
# Measurements, not categories
# ---------------------------------------------------------------------------

#' Intraclass correlation for repeated measurements
#'
#' Reliability of a measurement made on a continuous scale -- a probing depth,
#' a recession in millimetres, a radiographic bone level -- by several
#' examiners or on several occasions. Where a kappa asks how often two
#' examiners pick the same category, an intraclass correlation asks how much of
#' the variance in the measurements is real between-subject variance rather
#' than measurement error.
#'
#' @section Which of the six forms:
#' Shrout & Fleiss (1979) describe six, and they answer different questions.
#' `model`, `type` and `unit` select among them (the correspondence is also
#' reported back in the result's `form`):
#'
#' * `model = "oneway"` -- each subject was measured by a DIFFERENT set of
#'   examiners, drawn at random. Examiner effects cannot be separated from
#'   error, so `type` does not apply.
#' * `model = "twoway"` -- the same examiners measured every subject. Then:
#'   * `type = "agreement"` -- counts a constant difference between examiners
#'     as unreliability. This is the one a calibration exercise wants: an
#'     examiner who reads 1 mm deep than another is not interchangeable with
#'     them.
#'   * `type = "consistency"` -- ignores a constant difference and asks only
#'     whether the examiners rank subjects alike.
#' * `unit = "single"` -- the reliability of ONE measurement, which is what a
#'   survey records. `unit = "average"` -- the reliability of the mean of all
#'   the examiners, which is always higher and only applies if the published
#'   figure really is that mean.
#'
#' Choosing `"consistency"` where agreement is meant is the common error, and
#' it always reports the more flattering number.
#'
#' @section The intervals:
#' The intervals for the one-way forms and for the two-way consistency forms
#' are exact, from the F distribution. The two-way AGREEMENT forms have no
#' exact interval; the ones reported are the standard approximation (McGraw &
#' Wong 1996, Table 7), and the result marks them in `conf_exact`.
#'
#' @param ratings A matrix or data frame with one row per subject and one
#'   column per examiner or occasion. Rows with any `NA` are dropped, because
#'   the variance decomposition needs a complete design.
#' @param model `"twoway"` (the default) or `"oneway"`; see above.
#' @param type `"agreement"` (the default) or `"consistency"`. Ignored, with a
#'   warning if set, when `model = "oneway"`.
#' @param unit `"single"` (the default) or `"average"`.
#' @param conf_level The confidence level for the interval.
#'
#' @return A list with `icc`, `conf_low`, `conf_high`, `conf_level`,
#'   `conf_exact`, the F test (`statistic`, `df1`, `df2`, `p_value`), the mean
#'   squares in `mean_squares`, `n`, `raters` and `form` -- the Shrout & Fleiss
#'   name of the coefficient returned.
#'
#' @references
#' Shrout PE, Fleiss JL (1979). Intraclass correlations: uses in assessing
#' rater reliability. *Psychological Bulletin* 86(2), 420-428.
#' \doi{10.1037/0033-2909.86.2.420}
#'
#' McGraw KO, Wong SP (1996). Forming inferences about some intraclass
#' correlation coefficients. *Psychological Methods* 1(1), 30-46.
#' \doi{10.1037/1082-989X.1.1.30}
#'
#' @examples
#' # Shrout & Fleiss (1979), Table 1: six subjects rated by four judges.
#' judges <- matrix(c(
#'    9, 2, 5, 8,
#'    6, 1, 3, 2,
#'    8, 4, 6, 8,
#'    7, 1, 2, 6,
#'   10, 5, 6, 9,
#'    6, 2, 4, 7
#' ), nrow = 6, byrow = TRUE)
#'
#' round(icc(judges, model = "twoway", type = "agreement")$icc, 2)   # 0.29
#' round(icc(judges, model = "twoway", type = "consistency")$icc, 2) # 0.71
#'
#' @seealso [bland_altman()], which asks the other question about the same
#'   measurements: not how reliable they are, but how far apart they are in
#'   millimetres.
#' @export
icc <- function(ratings,
                model = c("twoway", "oneway"),
                type = c("agreement", "consistency"),
                unit = c("single", "average"),
                conf_level = 0.95) {
  model <- match.arg(model)
  type_given <- !missing(type)
  type <- match.arg(type)
  unit <- match.arg(unit)
  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      is.na(conf_level) || conf_level <= 0 || conf_level >= 1) {
    stop("`conf_level` must be a single number strictly between 0 and 1.", call. = FALSE)
  }
  if (identical(model, "oneway") && type_given) {
    warning(
      "`type` does not apply when `model = \"oneway\"`: each subject was measured by a different set of examiners, so an examiner effect cannot be told from error. Ignoring it.",
      call. = FALSE
    )
  }

  if (is.data.frame(ratings)) ratings <- as.matrix(ratings)
  if (!is.matrix(ratings) || !is.numeric(ratings) || ncol(ratings) < 2L) {
    stop(
      "`ratings` must be a numeric matrix or data frame with one row per subject and one column per examiner.",
      call. = FALSE
    )
  }
  complete <- !apply(is.na(ratings), 1L, any)
  if (sum(complete) < 2L) {
    stop(
      "an intraclass correlation needs at least two subjects measured by every examiner.",
      call. = FALSE
    )
  }
  ratings <- ratings[complete, , drop = FALSE]

  n <- nrow(ratings)
  k <- ncol(ratings)
  long <- data.frame(
    y = as.vector(ratings),
    subject = factor(rep(seq_len(n), times = k)),
    rater = factor(rep(seq_len(k), each = n))
  )
  aov_two <- stats::anova(stats::lm(y ~ subject + rater, data = long))
  BMS <- aov_two["subject", "Mean Sq"]
  JMS <- aov_two["rater", "Mean Sq"]
  EMS <- aov_two["Residuals", "Mean Sq"]
  aov_one <- stats::anova(stats::lm(y ~ subject, data = long))
  WMS <- aov_one["Residuals", "Mean Sq"]

  alpha <- 1 - conf_level
  exact <- TRUE

  if (identical(model, "oneway")) {
    form <- if (identical(unit, "single")) "ICC(1,1)" else "ICC(1,k)"
    value <- if (identical(unit, "single")) {
      (BMS - WMS) / (BMS + (k - 1L) * WMS)
    } else {
      (BMS - WMS) / BMS
    }
    f_stat <- BMS / WMS
    df1 <- n - 1L
    df2 <- n * (k - 1L)
    f_low <- f_stat / stats::qf(1 - alpha / 2, df1, df2)
    f_high <- f_stat * stats::qf(1 - alpha / 2, df2, df1)
    if (identical(unit, "single")) {
      conf_low <- (f_low - 1) / (f_low + k - 1L)
      conf_high <- (f_high - 1) / (f_high + k - 1L)
    } else {
      conf_low <- 1 - 1 / f_low
      conf_high <- 1 - 1 / f_high
    }
  } else if (identical(type, "consistency")) {
    form <- if (identical(unit, "single")) "ICC(3,1)" else "ICC(3,k)"
    value <- if (identical(unit, "single")) {
      (BMS - EMS) / (BMS + (k - 1L) * EMS)
    } else {
      (BMS - EMS) / BMS
    }
    f_stat <- BMS / EMS
    df1 <- n - 1L
    df2 <- (n - 1L) * (k - 1L)
    f_low <- f_stat / stats::qf(1 - alpha / 2, df1, df2)
    f_high <- f_stat * stats::qf(1 - alpha / 2, df2, df1)
    if (identical(unit, "single")) {
      conf_low <- (f_low - 1) / (f_low + k - 1L)
      conf_high <- (f_high - 1) / (f_high + k - 1L)
    } else {
      conf_low <- 1 - 1 / f_low
      conf_high <- 1 - 1 / f_high
    }
  } else {
    form <- if (identical(unit, "single")) "ICC(2,1)" else "ICC(2,k)"
    value_single <- (BMS - EMS) /
      (BMS + (k - 1L) * EMS + k * (JMS - EMS) / n)
    value <- if (identical(unit, "single")) {
      value_single
    } else {
      (BMS - EMS) / (BMS + (JMS - EMS) / n)
    }
    f_stat <- BMS / EMS
    df1 <- n - 1L
    df2 <- (n - 1L) * (k - 1L)
    # McGraw & Wong (1996) Table 7: no exact interval exists for the
    # agreement forms; this is their approximation.
    exact <- FALSE
    a <- (k * value_single) / (n * (1 - value_single))
    b <- 1 + (k * value_single * (n - 1L)) / (n * (1 - value_single))
    v <- (a * JMS + b * EMS)^2 /
      ((a * JMS)^2 / (k - 1L) + (b * EMS)^2 / ((n - 1L) * (k - 1L)))
    f_lower <- stats::qf(1 - alpha / 2, n - 1L, v)
    f_upper <- stats::qf(1 - alpha / 2, v, n - 1L)
    low_single <- (n * (BMS - f_lower * EMS)) /
      (f_lower * (k * JMS + (k * n - k - n) * EMS) + n * BMS)
    high_single <- (n * (f_upper * BMS - EMS)) /
      (k * JMS + (k * n - k - n) * EMS + n * f_upper * BMS)
    if (identical(unit, "single")) {
      conf_low <- low_single
      conf_high <- high_single
    } else {
      conf_low <- low_single * k / (1 + low_single * (k - 1L))
      conf_high <- high_single * k / (1 + high_single * (k - 1L))
    }
  }
  list(
    icc = value,
    form = form,
    model = model,
    type = if (identical(model, "oneway")) NA_character_ else type,
    unit = unit,
    conf_low = conf_low,
    conf_high = conf_high,
    conf_level = conf_level,
    conf_exact = exact,
    statistic = f_stat,
    df1 = df1,
    df2 = df2,
    p_value = stats::pf(f_stat, df1, df2, lower.tail = FALSE),
    mean_squares = c(between_subjects = BMS, between_raters = JMS,
                     residual = EMS, within_subjects = WMS),
    n = n,
    raters = k
  )
}

#' Bland-Altman limits of agreement for two measurements
#'
#' How far apart two ways of taking the same measurement actually are, in the
#' unit of the measurement. A correlation says whether two probes rank patients
#' alike; this says that one reads on average 0.4 mm deep than the other and
#' that any single pair of readings may differ by up to 1.8 mm -- which is the
#' sentence a clinician can act on.
#'
#' @section Why not a correlation:
#' Two instruments that always differ by exactly 2 mm correlate perfectly.
#' Agreement and association are different questions, and the limits of
#' agreement answer the one that matters when deciding whether a new probe can
#' replace an old one.
#'
#' @section Reading the result:
#' `bias` is the mean difference: a systematic offset, and its interval says
#' whether that offset is distinguishable from zero. The `limit_low` and
#' `limit_high` are the limits of agreement -- the range within which about 95%
#' of single differences fall -- and they are a description of the spread, not
#' an inference about it; their own intervals say how precisely the limits
#' themselves have been located.
#'
#' `proportional` tests whether the difference grows with the size of the
#' measurement, by regressing the difference on the mean. A significant slope
#' means the limits of agreement are misleading because the disagreement is not
#' constant across the range -- common with probing depths, where deep pockets
#' are harder to read reproducibly than shallow ones.
#'
#' @param x,y The two measurements for each subject, in the same order. A
#'   subject missing either is dropped.
#' @param conf_level The confidence level for the intervals around the bias and
#'   around each limit.
#' @param limit_sd How many standard deviations wide the limits of agreement
#'   are. The default 1.96 is Bland & Altman's and gives nominal 95% limits.
#'
#' @return A list with `bias` and its interval, `sd_diff`, `limit_low` and
#'   `limit_high` with an interval for each, `limit_sd`, `n`, the per-subject
#'   `differences` and `means`, and `proportional` -- a list of the regression
#'   `slope`, its `p_value` and the `conf_level` used.
#'
#' @references
#' Bland JM, Altman DG (1986). Statistical methods for assessing agreement
#' between two methods of clinical measurement. *Lancet* 327(8476), 307-310.
#' \doi{10.1016/S0140-6736(86)90837-8}
#'
#' Bland JM, Altman DG (1999). Measuring agreement in method comparison
#' studies. *Statistical Methods in Medical Research* 8(2), 135-160.
#' \doi{10.1177/096228029900800204}
#'
#' @examples
#' old <- c(3, 4, 5, 6, 4, 3, 7, 5, 4, 6)
#' new <- c(3, 5, 5, 7, 4, 4, 8, 5, 5, 6)
#' ba <- bland_altman(new, old)
#' round(c(ba$bias, ba$limit_low, ba$limit_high), 2)
#'
#' @seealso [icc()] for the reliability of the same measurements.
#' @export
bland_altman <- function(x, y, conf_level = 0.95, limit_sd = 1.96) {
  if (length(x) != length(y)) {
    stop(
      sprintf(
        "`x` and `y` must be the same length: got %d and %d. They are two measurements of the SAME subjects, in the same order.",
        length(x), length(y)
      ),
      call. = FALSE
    )
  }
  if (!is.numeric(x) || !is.numeric(y)) {
    stop("`x` and `y` must be numeric: these are measurements, not categories.", call. = FALSE)
  }
  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      is.na(conf_level) || conf_level <= 0 || conf_level >= 1) {
    stop("`conf_level` must be a single number strictly between 0 and 1.", call. = FALSE)
  }
  if (!is.numeric(limit_sd) || length(limit_sd) != 1L || is.na(limit_sd) || limit_sd <= 0) {
    stop("`limit_sd` must be a single positive number.", call. = FALSE)
  }

  keep <- !is.na(x) & !is.na(y)
  if (sum(keep) < 2L) {
    stop(
      "limits of agreement need at least two subjects measured both ways.",
      call. = FALSE
    )
  }
  x <- x[keep]
  y <- y[keep]
  n <- length(x)
  d <- x - y
  m <- (x + y) / 2
  bias <- mean(d)
  sd_diff <- stats::sd(d)
  tq <- stats::qt(1 - (1 - conf_level) / 2, n - 1L)

  se_bias <- sd_diff / sqrt(n)
  # Bland & Altman (1986): the variance of a limit is about 3 s^2 / n.
  se_limit <- sqrt(3 * sd_diff^2 / n)
  limit_low <- bias - limit_sd * sd_diff
  limit_high <- bias + limit_sd * sd_diff

  slope <- NA_real_
  slope_p <- NA_real_
  if (n >= 3L && stats::sd(m) > 0) {
    fit <- summary(stats::lm(d ~ m))$coefficients
    if ("m" %in% rownames(fit)) {
      slope <- fit["m", "Estimate"]
      slope_p <- fit["m", "Pr(>|t|)"]
    }
  }

  list(
    bias = bias,
    bias_conf_low = bias - tq * se_bias,
    bias_conf_high = bias + tq * se_bias,
    sd_diff = sd_diff,
    limit_low = limit_low,
    limit_low_conf_low = limit_low - tq * se_limit,
    limit_low_conf_high = limit_low + tq * se_limit,
    limit_high = limit_high,
    limit_high_conf_low = limit_high - tq * se_limit,
    limit_high_conf_high = limit_high + tq * se_limit,
    limit_sd = limit_sd,
    conf_level = conf_level,
    n = n,
    differences = d,
    means = m,
    proportional = list(slope = slope, p_value = slope_p, conf_level = conf_level)
  )
}
