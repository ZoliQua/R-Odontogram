# How much less information a mouth holds than its tooth count suggests.
#
# `model.R` says why a tooth-level `glm()` over-reports confidence and hands
# the nesting to `lme4` or `geepack`. This file answers the question that comes
# before fitting anything and the question that comes after: how much is the
# clustering actually costing, and how many patients does a study need because
# of it.
#
# The design effect is the ratio of the variance under the real, clustered
# design to the variance a simple random sample of the same size would have
# had. Kish's form, DEFF = 1 + (m - 1) * ICC, is the one quoted throughout
# survey methodology; it assumes clusters of equal size m, and unequal sizes
# inflate it further. Both the assumption and its direction are documented on
# the function rather than buried here.
#
# The intraclass correlation is estimated by the one-way random-effects
# analysis of variance, which needs nothing but base R and is the estimator
# cluster-trial sample-size work uses. For a binary outcome it is the standard
# analysis-of-variance estimator; it is not the only defensible one, and the
# documentation says so instead of implying that the number is unique.
#
# A negative variance component is possible and means the data give no
# evidence of clustering. It is reported as `icc = 0`, because a negative
# correlation of teeth within a mouth has no interpretation here, but the
# untruncated estimate is returned beside it as `icc_raw` so that nothing is
# hidden by the truncation.

#' The one-way analysis-of-variance intraclass correlation
#'
#' @param values Numeric outcome, one element per observation.
#' @param clusters Cluster identifier, the same length.
#' @return A list with `icc`, `icc_raw`, `between`, `within` and `m0`.
#' @noRd
anova_icc <- function(values, clusters) {
  split_values <- split(values, clusters)
  sizes <- lengths(split_values)
  k <- length(split_values)
  n <- sum(sizes)
  if (k < 2L || n <= k) {
    return(list(icc = NA_real_, icc_raw = NA_real_, between = NA_real_,
                within = NA_real_, m0 = NA_real_))
  }
  means <- vapply(split_values, mean, numeric(1))
  grand <- mean(values)
  ss_between <- sum(sizes * (means - grand)^2)
  ss_within <- sum(vapply(
    split_values, function(x) sum((x - mean(x))^2), numeric(1)
  ))
  ms_between <- ss_between / (k - 1L)
  ms_within <- ss_within / (n - k)
  # Unequal cluster sizes: the usual m0, not the arithmetic mean.
  m0 <- (n - sum(sizes^2) / n) / (k - 1L)
  between <- if (m0 > 0) (ms_between - ms_within) / m0 else NA_real_
  total <- between + ms_within
  raw <- if (is.finite(total) && total != 0) between / total else NA_real_
  list(
    icc = if (is.finite(raw)) max(raw, 0) else NA_real_,
    icc_raw = raw,
    between = between,
    within = ms_within,
    m0 = m0
  )
}

#' How much the clustering of teeth within mouths costs a study
#'
#' A mouth gives up to 32 teeth, 160 surfaces or 192 probing sites, and they
#' agree with each other. This reports how many independent observations such a
#' sample is actually worth.
#'
#' Use it before analysing tooth-, surface- or site-level data to see how far
#' the nominal sample size is from the effective one, and after a pilot study
#' to get the intraclass correlation that [sample_size_clustered()] needs.
#'
#' @section What the design effect means:
#' The design effect is the ratio between the variance an estimate has under
#' the real, clustered design and the variance it would have had under a simple
#' random sample of the same nominal size. A design effect of 4 means every
#' standard error is twice what an unclustered analysis would report, every
#' confidence interval is twice as wide, and the 2000 sites in hand carry the
#' information of 500.
#'
#' Kish's form, `1 + (m - 1) * ICC`, assumes clusters of equal size. Mouths are
#' not of equal size -- a patient with 20 teeth contributes fewer sites than one
#' with 28 -- and unequal sizes make the true design effect LARGER than this,
#' never smaller. So the figure returned is a floor.
#'
#' @section How the correlation is estimated, and what that leaves open:
#' By the one-way random-effects analysis of variance, the estimator used in
#' cluster-trial sample-size work. For a binary outcome, such as whether a site
#' bleeds, this is the standard analysis-of-variance estimator, but it is not
#' the only defensible one and a model-based estimate from a mixed model will
#' not agree with it exactly. Report which one a study used.
#'
#' A negative between-mouth variance component means the data show no evidence
#' of clustering at all. `icc` reports 0 in that case, because a negative
#' correlation of teeth within one mouth has no reading here, and `icc_raw`
#' carries the untruncated estimate so the truncation is visible.
#'
#' @section What it cannot tell you:
#' Whether the clustering was handled. This measures the cost; `odontogram_model()`
#' builds the model that pays it. A design effect of 1 does not license a
#' tooth-level `glm()` on the next dataset.
#'
#' @param charts A named list of [odontogram_chart()] objects, one per patient,
#'   as [odontogram_model()] takes.
#' @param outcome A column of `odontogram_table(chart, level)`. Logical columns
#'   are read as 0 and 1.
#' @param level The level at which the observations are nested in mouths.
#'
#' @section When there is nothing to measure:
#' A cohort in which no patient has the outcome charted is an error, not a
#' result, and the error comes from [odontogram_model()], which this function
#' builds its frame with. One function rules on that condition; this one does
#' not offer a second opinion. A cohort of a single patient is different: it
#' has data, but no between-mouth variance to estimate, so `icc` and
#' everything derived from it come back `NA`.
#'
#' @return A named numeric vector: `clusters` (mouths with data), `units`
#'   (observations), `mean_cluster_size`, `icc`, `icc_raw`, `design_effect` and
#'   `effective_n`.
#' @references Kish L. Survey Sampling. Wiley, 1965.
#'
#'   Donner A, Klar N. Design and Analysis of Cluster Randomization Trials in
#'   Health Research. Arnold, 2000.
#' @seealso [odontogram_model()], which builds the clustered model itself, and
#'   [sample_size_clustered()], which turns this correlation into a patient
#'   count. [icc()] answers a different question -- agreement between examiners
#'   rating the same mouths, not correlation of teeth within one mouth.
#' @export
#' @examples
#' charts <- list(
#'   a = read_odontogram(system.file(
#'     "extdata", "periodontal-record.json", package = "odontogram"
#'   )),
#'   b = read_odontogram(system.file(
#'     "extdata", "restored-mouth.json", package = "odontogram"
#'   ))
#' )
#' design_effect(charts, outcome = "pd", level = "site")
design_effect <- function(charts, outcome,
                          level = c("tooth", "surface", "site")) {
  level <- match.arg(level)
  built <- odontogram_model(charts, outcome = outcome, level = level,
                            fit = FALSE)
  frame <- built$data
  values <- frame[[outcome]]
  if (is.logical(values)) {
    values <- as.numeric(values)
  }
  if (!is.numeric(values)) {
    stop(
      "`", outcome, "` is ", class(values)[1L], ", and an intraclass ",
      "correlation needs a numeric or logical outcome. Reduce it to one ",
      "first, for instance to whether a value was charted at all.",
      call. = FALSE
    )
  }
  # No `NA` filter here on purpose. `odontogram_model()` returns only the rows
  # whose outcome was charted -- a site with no reading is absent from the
  # frame, not present as a missing value -- so a filter at this point would be
  # a second guard over a condition already settled, and dead. A test pins that
  # guarantee so this stays true.
  clusters <- as.character(frame$subject)

  k <- length(unique(clusters))
  n <- length(values)
  mean_size <- n / k
  estimate <- anova_icc(values, clusters)
  deff <- if (is.finite(estimate$icc)) {
    1 + (mean_size - 1) * estimate$icc
  } else {
    NA_real_
  }

  c(
    clusters = as.numeric(k),
    units = as.numeric(n),
    mean_cluster_size = mean_size,
    icc = estimate$icc,
    icc_raw = estimate$icc_raw,
    design_effect = deff,
    effective_n = if (is.finite(deff) && deff > 0) n / deff else NA_real_
  )
}

#' How many patients a clustered dental study needs
#'
#' Converts a sample size computed as though teeth were independent into the
#' number of teeth, surfaces or sites -- and the number of patients -- the
#' clustering actually requires.
#'
#' @section Why this is not optional:
#' A power calculation that ignores the nesting understates the required sample
#' by the design effect, which at site level is routinely between 3 and 10. A
#' study powered that way is underpowered by a factor of several before it
#' recruits anyone, and no analysis can repair it afterwards.
#'
#' @section Where the correlation comes from:
#' From a pilot study or a published one, through [design_effect()]. Guessing
#' it is not a neutral choice: the required sample is close to linear in the
#' correlation over the range dental data occupy, so halving the assumed
#' correlation roughly halves the study. Report the value used and its source.
#'
#' @param n_independent The sample size a calculation gives when observations
#'   are treated as independent.
#' @param icc The intraclass correlation of the outcome within mouths, between
#'   0 and 1.
#' @param cluster_size Observations expected per patient: teeth, surfaces or
#'   sites.
#'
#' @return A named numeric vector: `design_effect`, `units_required` and
#'   `clusters_required`, the last two rounded up to whole observations and
#'   whole patients.
#' @seealso [design_effect()] for the correlation this needs, and
#'   [odontogram_model()] for the analysis it sizes.
#' @export
#' @examples
#' # 400 sites would do if sites were independent. With six sites per patient
#' # and a within-mouth correlation of 0.3, they are not.
#' sample_size_clustered(400, icc = 0.3, cluster_size = 6)
sample_size_clustered <- function(n_independent, icc, cluster_size) {
  check_scalar <- function(x, name, min, max = Inf) {
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
        x < min || x > max) {
      stop("`", name, "` must be a single finite number in [", min, ", ",
           max, "].", call. = FALSE)
    }
  }
  check_scalar(n_independent, "n_independent", 1)
  check_scalar(icc, "icc", 0, 1)
  check_scalar(cluster_size, "cluster_size", 1)

  deff <- 1 + (cluster_size - 1) * icc
  units <- ceiling(n_independent * deff)
  c(
    design_effect = deff,
    units_required = units,
    clusters_required = ceiling(units / cluster_size)
  )
}
