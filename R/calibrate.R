# Taking two examiners' charts and producing the scores a kappa needs.
#
# The statistics live in `agreement.R` and know nothing about teeth. What is
# dental about examiner calibration is not the arithmetic -- it is deciding
# which observations are comparable at all, and the contract answers that
# rather than this file:
#
#   * `skipValue` says what a charted axis's absence MEANS. The engine writes an
#     axis only when it is set away from that value, so on an axis that always
#     applies, a tooth the document is silent about was scored at the skip
#     value: `mobility` absent is `none`, `pulpDx` absent is `normal`. Absence
#     is a score there, and dropping those teeth would throw away most of a
#     healthy mouth.
#
#   * `gated` says where that inference fails. `axes.json` carries the note in
#     full: the engine filters some axes by tooth and render context, the
#     predicate is NOT published, and "a gated axis missing from a tooth record
#     may mean either 'not charted' or 'did not apply to this tooth' -- never
#     assume the former." Eighteen of the forty-four axes are gated. On those,
#     a tooth neither examiner wrote anything about is not an agreement; it may
#     be a tooth neither was ever asked about, and counting it as an agreement
#     fills kappa's denominator with observations nobody made.
#
# Both facts are read from the specification at run time. Neither is restated
# here, because a calibration that disagreed with the contract about what an
# empty field means would be measuring something other than the examiners.

#' How two or more examiners' charts of the same mouths compare
#'
#' Pairs up examiners' records tooth by tooth on one clinical axis and reports
#' the agreement between them. This is the calibration step WHO survey
#' methodology requires before a survey and repeats during it, and it is the
#' step where a chart's empty fields decide the answer.
#'
#' @section What absence means, and why the contract has to say:
#' A chart writes an axis only when it is set away from its skip value, so most
#' teeth in a healthy mouth say nothing about most axes. Whether that silence
#' is a score depends on the axis, and `axes.json` publishes which:
#'
#' * On an axis that always applies, silence IS the skip value -- `none` for
#'   mobility, `normal` for a pulpal diagnosis. Every tooth is then comparable,
#'   and the agreement includes the teeth both examiners found healthy.
#' * On a **gated** axis the engine offers the field only in some tooth and
#'   render contexts, and does not publish the predicate. Silence there means
#'   either "not charted" or "did not apply", and the two cannot be told apart
#'   from the document.
#'
#' A gated axis is not simply dropped, though, because that would throw away
#' the disagreements that matter most. If ANY examiner charted the axis on a
#' tooth, the field demonstrably applied to that tooth, so the examiners who
#' wrote nothing scored it at its skip value -- one examiner finding calculus
#' where another found none is a real disagreement and is counted as one. Only
#' a tooth NO examiner charted is unreadable, and those are dropped and counted
#' in `dropped`.
#'
#' Counting those silences as agreement instead is the easy mistake and it is
#' not a small one: on a gated axis most teeth are silent, so kappa would be
#' computed over a denominator of observations nobody made and would come back
#' near 1 whatever the examiners did.
#'
#' The residual assumption is worth stating: the gate depends on each record's
#' own tooth and render context, so two examiners who disagree about the
#' context itself -- one charting a position as an implant and the other as a
#' natural tooth -- may not have been offered the same field. Calibrating
#' `toothSelection` first is what settles that, which is the next section.
#'
#' @section Calibrate `toothSelection` first:
#' Every other axis's denominator depends on which teeth the examiners think
#' are there. If they disagree about that, they are not scoring the same mouth,
#' and an agreement statistic on `mobility` is answering a question whose terms
#' they never settled. `toothSelection` is an ordinary axis here, so calibrate
#' it like any other -- first.
#'
#' @section Which teeth count:
#' The default denominator is the teeth the published periodontal reduction
#' counts as present, taken from the specification's own `presentSelections`
#' rather than decided here, so this cannot disagree with the 2017
#' classification's extent denominator. That definition keeps an extraction
#' socket and an unerupted tooth in scope and excludes only an implant and an
#' empty position. A socket agrees trivially on most axes, so a mouth with many
#' extractions will report a flattering kappa unless `teeth` narrows it; `units`
#' always says how many observations the statistic actually rests on.
#'
#' @param charts One entry per examiner, named. Each entry is either a single
#'   [odontogram_chart()] -- one subject -- or a named list of charts, one per
#'   subject, with the same subject names for every examiner.
#' @param axis The axis id to compare, as in [odontogram_axes()]. `enum` and
#'   `boolean` axes only: a `set` axis such as `caries` is several independent
#'   findings on one tooth rather than one score, and a `restoration` axis is
#'   recorded per surface.
#' @param statistic `"auto"` picks Cohen's kappa for two examiners and
#'   Fleiss's for more. `"cohen"`, `"weighted"` or `"fleiss"` force one;
#'   `"weighted"` needs exactly two examiners and an ordered `levels`.
#' @param levels The scale scored on. Defaults to the axis's published
#'   vocabulary, which is what the contract does guarantee -- the closed set of
#'   values. It does NOT guarantee an order, so `"weighted"` requires `levels`
#'   from you; see [weighted_kappa()].
#' @param weights Passed to [weighted_kappa()] when `statistic = "weighted"`.
#' @param teeth The FDI numbers to compare over. The default is the teeth
#'   present in every examiner's chart; see above.
#' @param third_molars Whether third molars are in scope when `teeth` is
#'   defaulted.
#' @param conf_level The confidence level for the agreement statistic.
#'
#' @return A list with `agreement` -- whichever of [cohen_kappa()],
#'   [weighted_kappa()] or [fleiss_kappa()] was computed -- plus `statistic`,
#'   `axis`, `kind`, `gated`, `skip_value`, `units` (the comparable
#'   observations), `dropped` (how many were not comparable, and why),
#'   `subjects`, `examiners`, and `scores`: the data frame actually fed to the
#'   statistic, one row per comparable subject-and-tooth with one column per
#'   examiner, so the result can be audited rather than trusted.
#'
#' @references
#' World Health Organization (2013). *Oral Health Surveys: Basic Methods*, 5th
#' edition. Geneva: WHO.
#'
#' @examples
#' first <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"mobility":"m2"},"26":{"mobility":"m1"},"36":{"mobility":"none"}}}'
#' )
#' second <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"mobility":"m2"},"26":{"mobility":"m2"},"36":{"mobility":"none"}}}'
#' )
#'
#' cal <- calibrate_examiners(list(a = first, b = second), axis = "mobility")
#' cal$agreement$kappa
#' cal$units
#'
#' # On a gated axis, only the teeth somebody charted can be scored. Here one
#' # examiner found calculus on 16 and 26 and the other only on 16, so those two
#' # teeth are the comparable ones and the other thirty are dropped.
#' with_calculus <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"calculus":true},"26":{"calculus":true}}}'
#' )
#' one_only <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{"16":{"calculus":true}}}'
#' )
#' gated <- calibrate_examiners(
#'   list(a = with_calculus, b = one_only), axis = "calculus"
#' )
#' c(units = gated$units, dropped = gated$dropped)
#'
#' @seealso [cohen_kappa()], [weighted_kappa()], [fleiss_kappa()] for the
#'   statistics themselves, and [odontogram_axes()] for which axes are gated.
#' @export
calibrate_examiners <- function(charts,
                                axis,
                                statistic = c("auto", "cohen", "weighted", "fleiss"),
                                levels = NULL,
                                weights = c("quadratic", "linear"),
                                teeth = NULL,
                                third_molars = TRUE,
                                conf_level = 0.95) {
  statistic <- match.arg(statistic)
  examiners <- calibration_examiners(charts)
  subjects <- names(examiners[[1L]])

  spec <- axis_spec(axis)
  kind <- spec$kind
  if (!kind %in% c("enum", "boolean")) {
    stop(
      sprintf(
        paste0(
          "`%s` is a `%s` axis, which is not one score per tooth.\n",
          "A `set` axis records several independent findings on the same tooth and a `restoration`\n",
          "axis records one per surface, so there is no single category for two examiners to agree on.\n",
          "Calibrate one member at a time from `odontogram_table(chart, \"tooth\")`."
        ),
        axis, kind
      ),
      call. = FALSE
    )
  }
  gated <- isTRUE(spec$gated)
  skip_value <- if (is.null(spec$skipValue)) NA_character_ else spec$skipValue
  column <- camel_to_snake(axis)

  teeth <- if (is.null(teeth)) {
    calibration_present_teeth(examiners, third_molars)
  } else {
    calibration_teeth(teeth, third_molars)
  }
  if (length(teeth) == 0L) {
    stop(
      "no tooth is present in every examiner's chart, so there is nothing to compare.",
      call. = FALSE
    )
  }

  scores <- calibration_scores(examiners, subjects, teeth, column, kind,
                               gated, skip_value)
  cols <- names(examiners)
  keep <- scores$comparable & !Reduce(`|`, lapply(scores[cols], is.na))
  dropped <- sum(!keep)
  scores <- scores[keep, setdiff(names(scores), "comparable"), drop = FALSE]
  rownames(scores) <- NULL
  if (nrow(scores) == 0L) {
    stop(
      sprintf(
        paste0(
          "no subject and tooth was comparable on `%s`.\n",
          if (gated) {
            "It is a gated axis and no examiner charted it on any tooth, so the field may never have been offered."
          } else {
            "Every tooth was silent on an axis whose silence could not be resolved to a score."
          }
        ),
        axis
      ),
      call. = FALSE
    )
  }

  if (identical(statistic, "auto")) {
    statistic <- if (length(cols) == 2L) "cohen" else "fleiss"
  }
  if (is.null(levels)) {
    if (identical(statistic, "weighted")) {
      # Defaulting here would hand `weighted_kappa()` the contract's
      # presentation order as if it were a clinical one, which is exactly what
      # that function refuses to assume. The refusal has to survive this layer.
      stop(
        paste0(
          "`levels` is required for `statistic = \"weighted\"`: it needs the ordered scale, lowest grade first.\n",
          "The specification publishes this axis's values as a closed SET, which is all a nominal kappa needs,\n",
          "but it does not say which axes are graded, so the order cannot be taken from it here either."
        ),
        call. = FALSE
      )
    }
    levels <- calibration_levels(axis, kind, skip_value)
  }
  if (statistic %in% c("cohen", "weighted") && length(cols) != 2L) {
    stop(
      sprintf(
        "`statistic = \"%s\"` compares exactly two examiners; %d were given. Use `\"fleiss\"`.",
        statistic, length(cols)
      ),
      call. = FALSE
    )
  }

  agreement <- switch(statistic,
    cohen = cohen_kappa(scores[[cols[[1L]]]], scores[[cols[[2L]]]],
                        levels = levels, conf_level = conf_level),
    weighted = weighted_kappa(scores[[cols[[1L]]]], scores[[cols[[2L]]]],
                              levels = levels, weights = weights,
                              conf_level = conf_level),
    fleiss = fleiss_kappa(as.matrix(scores[cols]), levels = levels,
                          conf_level = conf_level)
  )

  list(
    agreement = agreement,
    statistic = statistic,
    axis = axis,
    kind = kind,
    gated = gated,
    skip_value = skip_value,
    units = nrow(scores),
    dropped = dropped,
    dropped_reason = if (!gated) {
      "the axis always applies, so silence is its skip value and every tooth in scope was comparable"
    } else {
      "a gated axis: a tooth NO examiner charted may never have been offered the field, so it cannot be scored either way"
    },
    subjects = subjects,
    examiners = cols,
    teeth = teeth,
    scores = scores
  )
}

#' Normalise the `charts` argument to examiner -> subject -> chart
#'
#' @param charts The user's argument.
#' @return A named list of named lists of charts.
#' @noRd
calibration_examiners <- function(charts) {
  if (!is.list(charts) || length(charts) < 2L) {
    stop(
      "`charts` must be a named list with one entry per examiner, and calibration needs at least two.",
      call. = FALSE
    )
  }
  if (is.null(names(charts)) || any(!nzchar(names(charts))) || anyDuplicated(names(charts))) {
    stop(
      "`charts` must be named, one distinct name per examiner: the names are how the result reports who read what.",
      call. = FALSE
    )
  }

  out <- lapply(names(charts), function(who) {
    entry <- charts[[who]]
    if (is_odontogram_chart(entry)) {
      return(stats::setNames(list(entry), "1"))
    }
    if (!is.list(entry) || length(entry) == 0L) {
      stop(
        sprintf(
          "examiner `%s` gave neither a chart nor a list of charts.",
          who
        ),
        call. = FALSE
      )
    }
    if (!all(vapply(entry, is_odontogram_chart, logical(1)))) {
      stop(
        sprintf("every element of examiner `%s`'s list must be an `odontogram_chart`.", who),
        call. = FALSE
      )
    }
    if (is.null(names(entry)) || any(!nzchar(names(entry)))) {
      stop(
        sprintf(
          "examiner `%s`'s charts must be named by subject, so that each examiner's chart can be matched to the same mouth.",
          who
        ),
        call. = FALSE
      )
    }
    entry
  })
  names(out) <- names(charts)

  subjects <- names(out[[1L]])
  for (who in names(out)[-1L]) {
    if (!setequal(names(out[[who]]), subjects)) {
      missing_here <- setdiff(subjects, names(out[[who]]))
      extra_here <- setdiff(names(out[[who]]), subjects)
      stop(
        sprintf(
          "examiner `%s` did not read the same subjects as `%s`%s%s. Agreement is only defined over mouths both examined.",
          who, names(out)[[1L]],
          if (length(missing_here)) sprintf("; missing %s", paste(missing_here, collapse = ", ")) else "",
          if (length(extra_here)) sprintf("; extra %s", paste(extra_here, collapse = ", ")) else ""
        ),
        call. = FALSE
      )
    }
    out[[who]] <- out[[who]][subjects]
  }
  out
}

#' The teeth present in every examiner's chart of every subject
#'
#' @param examiners The normalised examiner map.
#' @param third_molars Whether third molars are in scope.
#' @return FDI numbers, in chart order.
#' @noRd
calibration_present_teeth <- function(examiners, third_molars) {
  sets <- list()
  for (subject_charts in examiners) {
    for (chart in subject_charts) {
      sets[[length(sets) + 1L]] <- present_teeth(chart, third_molars)
    }
  }
  calibration_teeth(Reduce(intersect, sets), third_molars)
}

#' Put a set of tooth numbers in chart order, refusing anything that is not one
#'
#' @param teeth FDI numbers, in any order.
#' @param third_molars Whether third molars are in scope.
#' @return FDI numbers in the engine's own tooth order.
#' @noRd
calibration_teeth <- function(teeth, third_molars) {
  teeth <- as.character(teeth)
  unknown <- setdiff(teeth, fdi_teeth())
  if (length(unknown) > 0L) {
    stop(
      sprintf(
        "`teeth` must be FDI permanent tooth numbers; %s %s not.",
        paste(sprintf("`%s`", sort(unknown)), collapse = ", "),
        if (length(unknown) == 1L) "is" else "are"
      ),
      call. = FALSE
    )
  }
  in_order <- fdi_teeth()
  if (!third_molars) {
    in_order <- in_order[!is_third_molar(in_order)]
  }
  in_order[in_order %in% teeth]
}

#' The published vocabulary of an axis, as a category set
#'
#' The contract guarantees the SET of values, which is what a nominal kappa
#' needs. It does not guarantee an order, which is why this is not used to
#' weight anything.
#'
#' @param axis The axis id.
#' @param kind The axis kind.
#' @param skip_value The axis's skip value.
#' @return A character vector of levels.
#' @noRd
calibration_levels <- function(axis, kind, skip_value) {
  if (identical(kind, "boolean")) {
    return(c("FALSE", "TRUE"))
  }
  values <- axis_values(axis)$value
  if (!is.na(skip_value) && !skip_value %in% values) {
    values <- c(skip_value, values)
  }
  values
}

#' One row per subject and tooth, one column per examiner
#'
#' Resolves what an empty field means from the contract: the skip value on an
#' axis that always applies, and nothing at all on a gated one.
#'
#' @param examiners The normalised examiner map.
#' @param subjects The subject names.
#' @param teeth The teeth in scope.
#' @param column The axis's column name in `odontogram_table()`.
#' @param kind The axis kind.
#' @param gated Whether the axis is gated.
#' @param skip_value The axis's skip value.
#' @return A data frame of `subject`, `tooth` and one column per examiner.
#' @noRd
calibration_scores <- function(examiners, subjects, teeth, column, kind,
                               gated, skip_value) {
  read_one <- function(chart) {
    table <- odontogram_table(chart, "tooth", include_skip = TRUE, complete = TRUE)
    if (!column %in% names(table)) {
      stop(
        sprintf(
          "the chart carries no `%s` column. The specification declares the axis but this document's level does not expose it.",
          column
        ),
        call. = FALSE
      )
    }
    as.character(table[[column]][match(teeth, table$tooth)])
  }

  out <- data.frame(
    subject = rep(subjects, each = length(teeth)),
    tooth = rep(teeth, times = length(subjects)),
    stringsAsFactors = FALSE
  )
  who_all <- names(examiners)
  for (who in who_all) {
    out[[who]] <- unlist(
      lapply(subjects, function(s) read_one(examiners[[who]][[s]])),
      use.names = FALSE
    )
  }

  silent <- as.matrix(is.na(out[who_all]))
  # An axis that always applied was simply left at its skip value.
  # A gated axis that SOMEBODY charted on this tooth demonstrably applied to
  # it, so the examiners who wrote nothing scored it at the skip value too;
  # only a tooth nobody charted is unreadable.
  out$comparable <- if (gated) !apply(silent, 1L, all) else rep(TRUE, nrow(out))

  filler <- if (identical(kind, "boolean")) "FALSE" else skip_value
  if (!is.na(filler)) {
    for (who in who_all) {
      fill <- is.na(out[[who]]) & out$comparable
      out[[who]][fill] <- filler
    }
  }
  out
}
