# Comparing groups without pretending teeth are independent.
#
# A mouth contributes up to 32 teeth, 160 surfaces or 192 probing sites, and
# they are not 32, 160 or 192 independent observations: a patient with
# periodontitis has deep pockets everywhere, and one without has none anywhere.
# Treating them as independent inflates the sample size by roughly the number
# of teeth per mouth, which shrinks every standard error and every p-value to
# the point where a difference of no clinical size becomes overwhelmingly
# significant.
#
# This is the most common statistical error in the dental literature, and it is
# not subtle: a `glm()` over 2000 sites from 50 patients reports an effective n
# of 2000. The fix is to model the clustering -- a random effect per mouth, or
# a GEE whose cluster is the mouth -- and both live in packages this one
# suggests rather than depends on.
#
# What this file does NOT do is fit anything by itself. It assembles the long
# frame with the cluster column that the chart documents do not carry, states
# the formula with the nesting in it, and hands both to `lme4` or `geepack`.

#' A clustered model of a charted outcome, with the nesting already in it
#'
#' Builds the data frame and the model formula for comparing groups of patients
#' at tooth, surface or probing-site level -- the level at which the
#' observations are nested inside mouths and are not independent.
#'
#' @section Why not just use `glm()`:
#' Because it would answer with far more confidence than the data hold. One
#' mouth gives up to 192 probing sites, and they agree with each other: a
#' patient either has periodontitis or does not. Counting them as 192
#' independent observations multiplies the effective sample size by the number
#' of sites per mouth, and every standard error shrinks by roughly the square
#' root of that. A clinically meaningless difference then arrives with a
#' decisive p-value. This is the commonest statistical error in the dental
#' literature.
#'
#' Person-level summaries -- a DMFT per patient, a bleeding percentage per
#' patient -- have no such problem, and a t-test on those is sound. The problem
#' begins exactly when the unit of analysis drops below the mouth.
#'
#' @section Which approach:
#' * `"gee"` -- a population-average model (Liang & Zeger 1986). The coefficient
#'   is the difference between GROUPS, which is usually the question a survey
#'   asks. Robust to getting the correlation structure wrong, and needs fewer
#'   clusters than a mixed model needs to be stable.
#' * `"mixed"` -- a subject-specific model (Laird & Ware 1982). The coefficient
#'   is the difference WITHIN a patient, conditional on their own random effect.
#'   For a non-identity link the two are not the same number, and reporting one
#'   as if it were the other is a real error rather than a matter of taste.
#'
#' At `"surface"` and `"site"` level a mixed model nests teeth inside mouths as
#' well; a GEE clusters on the mouth alone, which already absorbs correlation
#' at every level inside it.
#'
#' @section What counts as an observation:
#' One row per charted tooth, surface or site. A tooth charted at an axis's skip
#' value -- `mobility` written as `none` -- IS an observation: the examiner
#' looked and found nothing, and dropping it would model only the damaged teeth.
#' A tooth the document does not carry at all contributes no row, because this
#' will not invent observations: if a mouth charted as entirely healthy should
#' contribute its sound teeth, those teeth have to be in the document, or the
#' frame assembled by hand from `odontogram_table(chart, level, complete =
#' TRUE)`.
#'
#' On one of the gated axes the distinction is not available even in principle;
#' `axes.json` says so itself. See [calibrate_examiners()], which has the same
#' problem and documents it at length.
#'
#' @section What this does not verify:
#' This function assembles the frame and the formula and, with `fit = TRUE`,
#' passes them to `lme4` or `geepack`. It does not check that the model
#' converged, that the correlation structure fits, that the number of clusters
#' is adequate, or that the outcome's distribution suits the family. Those are
#' the modelling decisions; this removes only the one that has a single right
#' answer -- that the clustering must be in the model at all.
#'
#' @param charts A named list of `odontogram_chart` objects, one per subject.
#'   The names are the subject identifiers and become the cluster, so they are
#'   required: the clustering is the entire point.
#' @param outcome The column to model, as it appears in
#'   [odontogram_table()] at `level` -- for example `"mobility"` at tooth
#'   level, or `"bop"` or `"pd"` at site level.
#' @param groups The group each subject belongs to: a vector named by subject,
#'   or `NULL` for an intercept-only model. Subjects must match `charts`.
#' @param level `"tooth"`, `"surface"` or `"site"`.
#' @param approach `"gee"` or `"mixed"`; see above.
#' @param family A family name passed to the fitting function: `"binomial"`
#'   for a present/absent outcome, `"gaussian"` for millimetres, `"poisson"`
#'   for a count.
#' @param fit Whether to fit the model. `FALSE`, the default, returns the
#'   ingredients without requiring the suggested package to be installed.
#'
#' @return A list with `data` (the long frame, with `subject`, `tooth` and the
#'   outcome), `formula`, `cluster`, `approach`, `family`, `level`, `subjects`,
#'   `observations`, `call_text` -- the exact call `fit = TRUE` would make, so
#'   it can be run, read or adapted by hand -- and `fit`, the fitted model or
#'   `NULL`.
#'
#' @references
#' Liang KY, Zeger SL (1986). Longitudinal data analysis using generalized
#' linear models. *Biometrika* 73(1), 13-22. \doi{10.1093/biomet/73.1.13}
#'
#' Laird NM, Ware JH (1982). Random-effects models for longitudinal data.
#' *Biometrics* 38(4), 963-974. \doi{10.2307/2529876}
#'
#' @examples
#' charts <- list(
#'   p1 = read_odontogram(
#'     '{"version":"2.22","globals":{},"teeth":{"16":{"mobility":"m2"}}}'
#'   ),
#'   p2 = read_odontogram(
#'     '{"version":"2.22","globals":{},"teeth":{"16":{"mobility":"none"}}}'
#'   )
#' )
#'
#' spec <- odontogram_model(
#'   charts, outcome = "mobility", groups = c(p1 = "test", p2 = "control")
#' )
#' spec$formula
#' spec$call_text
#' spec$observations
#'
#' @seealso [dmft_distribution()] and [cohort_prevalence()] for summaries that
#'   need no model, and [calibrate_examiners()] for agreement rather than
#'   effect.
#' @export
odontogram_model <- function(charts,
                             outcome,
                             groups = NULL,
                             level = c("tooth", "surface", "site"),
                             approach = c("gee", "mixed"),
                             family = "binomial",
                             fit = FALSE) {
  level <- match.arg(level)
  approach <- match.arg(approach)
  if (!is.character(outcome) || length(outcome) != 1L || is.na(outcome)) {
    stop("`outcome` must be a single column name.", call. = FALSE)
  }
  if (!is.character(family) || length(family) != 1L || is.na(family)) {
    stop("`family` must be a single family name, such as \"binomial\".", call. = FALSE)
  }
  if (!is.list(charts) || length(charts) == 0L) {
    stop("`charts` must be a non-empty list of `odontogram_chart` objects.", call. = FALSE)
  }
  if (is.null(names(charts)) || any(!nzchar(names(charts))) || anyDuplicated(names(charts))) {
    stop(
      paste0(
        "`charts` must be named with one distinct subject identifier each.\n",
        "The subject is the cluster: without it there is nothing to model the nesting over,\n",
        "and the whole reason for this function is that teeth inside one mouth are not independent."
      ),
      call. = FALSE
    )
  }
  for (who in names(charts)) {
    if (!is_odontogram_chart(charts[[who]])) {
      stop(sprintf("`charts[[\"%s\"]]` is not an `odontogram_chart`.", who), call. = FALSE)
    }
  }
  subjects <- names(charts)

  if (!is.null(groups)) {
    if (is.null(names(groups))) {
      stop(
        "`groups` must be named by subject, so each subject's group is unambiguous.",
        call. = FALSE
      )
    }
    if (!setequal(names(groups), subjects)) {
      stop(
        sprintf(
          "`groups` and `charts` name different subjects%s%s.",
          if (length(setdiff(subjects, names(groups)))) {
            sprintf("; no group for %s", paste(setdiff(subjects, names(groups)), collapse = ", "))
          } else {
            ""
          },
          if (length(setdiff(names(groups), subjects))) {
            sprintf("; no chart for %s", paste(setdiff(names(groups), subjects), collapse = ", "))
          } else {
            ""
          }
        ),
        call. = FALSE
      )
    }
    if (length(unique(groups)) < 2L) {
      stop(
        "`groups` has only one group, so there is nothing to compare. Pass `groups = NULL` for an intercept-only model.",
        call. = FALSE
      )
    }
  }

  rows <- lapply(subjects, function(who) {
    table <- odontogram_table(charts[[who]], level, include_skip = TRUE,
                              complete = FALSE)
    if (!outcome %in% names(table)) {
      stop(
        sprintf(
          "`%s` is not a column of `odontogram_table(chart, \"%s\")`. Its columns are: %s.",
          outcome, level, paste(names(table), collapse = ", ")
        ),
        call. = FALSE
      )
    }
    keep <- !is.na(table[[outcome]])
    if (!any(keep)) {
      return(NULL)
    }
    out <- table[keep, , drop = FALSE]
    out$subject <- who
    if (!is.null(groups)) out$group <- unname(groups[[who]])
    out
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0L) {
    stop(
      sprintf(
        "no subject has a charted `%s` at %s level, so there is nothing to model.",
        outcome, level
      ),
      call. = FALSE
    )
  }
  data <- do.call(rbind, rows)
  rownames(data) <- NULL
  data$subject <- factor(data$subject, levels = subjects)
  if (!is.null(groups)) data$group <- factor(data$group)

  predictor <- if (is.null(groups)) "1" else "group"
  nests_teeth <- !identical(level, "tooth")

  if (identical(approach, "mixed")) {
    random <- if (nests_teeth) "(1 | subject/tooth)" else "(1 | subject)"
    formula <- stats::as.formula(
      sprintf("%s ~ %s + %s", outcome, predictor, random),
      env = baseenv()
    )
    # A gaussian mixed model is `lmer()`; routing it through `glmer()` with
    # `family = gaussian` is the deprecated shortcut and warns.
    call_text <- if (identical(family, "gaussian")) {
      sprintf("lme4::lmer(%s ~ %s + %s, data = <data>)", outcome, predictor, random)
    } else {
      sprintf(
        "lme4::glmer(%s ~ %s + %s, data = <data>, family = %s)",
        outcome, predictor, random, family
      )
    }
  } else {
    formula <- stats::as.formula(
      sprintf("%s ~ %s", outcome, predictor),
      env = baseenv()
    )
    call_text <- sprintf(
      "geepack::geeglm(%s ~ %s, data = <data>, id = subject, family = %s, corstr = \"exchangeable\")",
      outcome, predictor, family
    )
  }

  fitted <- NULL
  if (isTRUE(fit)) {
    fitted <- odontogram_model_fit(approach, formula, data, family)
  }

  list(
    data = data,
    formula = formula,
    cluster = "subject",
    nests_teeth = nests_teeth,
    approach = approach,
    family = family,
    level = level,
    outcome = outcome,
    subjects = subjects,
    observations = nrow(data),
    observations_per_subject = c(table(data$subject)),
    call_text = call_text,
    fit = fitted
  )
}

#' Hand the assembled model to the package that fits it
#'
#' Kept apart so that building the ingredients never needs a suggested package
#' installed, and so the refusal says what to install rather than failing on a
#' missing function.
#'
#' @param approach `"gee"` or `"mixed"`.
#' @param formula The assembled formula.
#' @param data The long frame.
#' @param family The family name.
#' @return The fitted model.
#' @noRd
odontogram_model_fit <- function(approach, formula, data, family) {
  package <- if (identical(approach, "mixed")) "lme4" else "geepack"
  if (!requireNamespace(package, quietly = TRUE)) {
    stop(
      sprintf(
        paste0(
          "fitting a %s model needs the `%s` package, which is suggested rather than required:\n",
          "  install.packages(\"%s\")\n",
          "The frame and the formula are built without it -- call with `fit = FALSE` and use\n",
          "`$data` and `$call_text` to fit it yourself."
        ),
        if (identical(approach, "mixed")) "mixed" else "GEE", package, package
      ),
      call. = FALSE
    )
  }
  if (identical(approach, "mixed")) {
    if (identical(family, "gaussian")) {
      lmer <- getExportedValue("lme4", "lmer")
      return(lmer(formula, data = data))
    }
    glmer <- getExportedValue("lme4", "glmer")
    glmer(formula, data = data, family = family)
  } else {
    geeglm <- getExportedValue("geepack", "geeglm")
    geeglm(formula, data = data, id = data$subject, family = family,
           corstr = "exchangeable")
  }
}
