# Which parts of a drawing a finding shows.
#
# `geometry.rds` holds the forty tooth drawings and `anatomy.json` says which
# draws which tooth. Neither says what a FINDING does to one, and `axes.json`
# only half does: it carries an `svgLayer` for 21 of the 39 activations, and
# only where the activation is a clean id. Every restoration, every filling, the
# broken-crown variants, the radix and crown-prep substrates, the pulp glyphs
# and the per-surface recurrent-caries and defect markers are decided by the
# engine's renderer, by naming conventions that are written down nowhere.
#
# So they are published, in `render.json`, DERIVED BY RUNNING that renderer --
# and read here rather than reproduced. Reproducing them was never an option:
# `filling-{material}-{surface}` and `{material}-crown` look obvious enough to
# retype and a convention guessed wrong draws a plausible chart that is quietly
# wrong, which is the kind of error a picture hides.
#
# This file is the reader and the resolver. [tooth_layers()] turns one tooth's
# record into the set of element ids a chart shows for it; `plot-chart.R` turns
# that set into a drawing.

#' The published render contract
#'
#' @return The parsed `render.json`.
#' @noRd
render_spec <- function() {
  # Read WITHOUT vector simplification, which is load-bearing rather than
  # fussy: a rule's `axes` distinguish a scalar from a one-element array, and
  # simplification collapses the two. `{"toothSelection": "implant"}` is an
  # equality and `{"caries": ["caries-occlusal"]}` is a containment, and after
  # simplification both are a length-one character vector.
  spec_json("render.json", simplify_vector = FALSE)
}

#' One view of the render contract
#'
#' @param view `"front"` or `"occlusal"`.
#' @return That view's `contexts`, `rules` and `vectors`.
#' @noRd
render_view <- function(view = c("front", "occlusal")) {
  view <- match.arg(view)
  render_spec()[["views"]][[view]]
}

#' How a chart's findings become visible parts of a drawing
#'
#' The published convention for reading [tooth_layers()]: which element an id
#' names, when it is drawn, in what order the rules apply, and what a rule naming
#' an element a given template does not have means.
#'
#' It is published in words because none of it can be read off the data. The
#' rule ORDER is load-bearing -- a later rule is what says one finding replaces
#' another -- and the no-op-on-absence convention is the difference between a
#' template that simply lacks a layer and a consumer that has got the name
#' wrong.
#'
#' @return A list with `element`, `rule`, `order`, `seed` and `absent`, plus the
#'   document's `spec_version`.
#'
#' @examples
#' render_convention()$order
#'
#' @seealso [tooth_layers()], which implements it.
#' @export
render_convention <- function() {
  spec <- render_spec()
  c(spec[["switch"]], list(spec_version = spec[["specVersion"]]))
}

#' What the published render contract covers
#'
#' One row per view: the template the engine's own renderer was run on to derive
#' that view's rules, how many rules came out, and how many complete states are
#' published beside them for checking a composition of those rules.
#'
#' @return A data frame with `view`, `probe_template`, `probe_tooth`,
#'   `contexts`, `rules` and `vectors`.
#'
#' @examples
#' render_info()
#'
#' @seealso [tooth_layers()] for the composition itself,
#'   [render_convention()] for how to read its result.
#' @export
render_info <- function() {
  views <- render_spec()[["views"]]
  do.call(rbind, lapply(names(views), function(name) {
    view <- views[[name]]
    data.frame(
      view = name,
      probe_template = json_scalar_chr(view[["probeTemplate"]]),
      probe_tooth = as.integer(view[["probeTooth"]]),
      contexts = length(view[["contexts"]]),
      rules = length(view[["rules"]]),
      vectors = length(view[["vectors"]]),
      row.names = NULL,
      stringsAsFactors = FALSE
    )
  }))
}

#' Does a chart record carry what a rule asks for?
#'
#' A rule's `axes` are a PATTERN, not an equality: an array matches by
#' containment and an object by its entries, so a rule keyed on one carious
#' surface applies to a tooth carrying three. That is the published semantics and
#' not a convenience -- a rule per combination of surfaces would be a document
#' nobody could read.
#'
#' @param axes A rule's `axes`.
#' @param record One tooth's record from a chart document.
#' @return `TRUE` when the rule applies.
#' @noRd
rule_applies <- function(axes, record) {
  for (field in names(axes)) {
    want <- axes[[field]]
    got <- record[[field]]
    # Compared as character throughout. A chart document read from JSON, a chart
    # assembled in R and the spec itself disagree about whether `TRUE` is
    # logical and whether `3` is integer or double, and none of those
    # differences is a clinical one.
    ok <- if (is.list(want) && !is.null(names(want))) {
      # A JSON object: every entry must be present, with that value.
      !is.null(got) && all(vapply(
        names(want),
        function(k) identical(as.character(got[[k]]), as.character(want[[k]])),
        logical(1L)
      ))
    } else if (is.list(want)) {
      # A JSON array: containment, not equality. A rule keyed on one carious
      # surface has to fire on a tooth carrying three.
      all(as.character(unlist(want)) %in% as.character(unlist(got)))
    } else {
      length(got) == 1L && identical(as.character(unlist(got)), as.character(want))
    }
    if (!isTRUE(ok)) {
      return(FALSE)
    }
  }
  TRUE
}

#' The context a tooth's record is read in
#'
#' Which baseline applies is decided by `toothSelection` alone, and the document
#' lists the values that select each one rather than describing them -- so this
#' does not have to reproduce the engine's own present/implant/milk-tooth
#' predicates.
#'
#' @param view A view of the render contract.
#' @param record One tooth's record.
#' @return The matching context.
#' @noRd
render_context_for <- function(view, record) {
  selection <- json_scalar_chr(record[["toothSelection"]])
  if (is.na(selection)) {
    # The axis's skip value: a record that does not mention tooth status is a
    # present tooth, which is what the engine's own default state says.
    selection <- "tooth-base"
  }
  for (context in view[["contexts"]]) {
    if (selection %in% unlist(context[["toothSelection"]])) {
      return(context)
    }
  }
  stop(
    sprintf(
      "`%s` is not a tooth status the render contract has a context for. See `odontogram_axes()`.",
      selection
    ),
    call. = FALSE
  )
}

#' Apply the published caries severity ramp
#'
#' A charted severity RESTYLES a surface's caries element after the rules have
#' been applied: the recurrent table when the surface also carries a filling,
#' the primary table when it does not. It is published as a table rather than as
#' rules because the alternative is forty-two rules that differ only in an
#' opacity.
#'
#' @param visible The named list built so far.
#' @param record One tooth's record.
#' @return `visible`, with the charted surfaces restyled.
#' @noRd
apply_severity <- function(visible, record) {
  severities <- record[["cariesSeverity"]]
  if (is.null(severities) || length(severities) == 0L) {
    return(visible)
  }
  ramp <- render_spec()[["severity"]]
  charted <- unlist(record[["caries"]])
  filled <- names(record[["fillingSurfaceMaterials"]])
  for (surface in names(severities)) {
    if (!paste0("caries-", surface) %in% charted) {
      next
    }
    recurrent <- surface %in% filled
    style <- (if (recurrent) ramp[["recurrent"]] else ramp[["primary"]])[[
      as.character(severities[[surface]])
    ]]
    id <- paste0(if (recurrent) "subcaries-" else "caries-", surface)
    if (is.null(style) || is.null(visible[[id]])) {
      # Not an error: the surface's element may simply not exist on this
      # template -- a lingual lesion has nothing to paint on a buccal aspect.
      next
    }
    visible[[id]] <- utils::modifyList(style, list(id = id))
  }
  visible
}

#' What a chart shows for one tooth
#'
#' Resolves one tooth's record into the set of drawing elements a chart makes
#' visible for it, by composing the published render rules the way
#' [render_convention()] states: start from the context baseline its tooth status
#' selects, then apply every matching rule in published order, removing what it
#' hides and adding what it shows.
#'
#' The result is what [plot_chart()] draws. It is exposed because the set itself
#' is often the question -- which findings a chart would show, whether a layer a
#' template does not carry was asked for, what changed between a status and a
#' plan chart -- and because a consumer drawing by other means needs it.
#'
#' @section What an id names:
#' Either a `<g>` layer or a single shape: [tooth_geometry()] publishes both
#' under one namespace and roughly half the ids here are shapes. An element is
#' drawn when its own id and every ancestor layer's id are visible; a shape with
#' no id of its own inherits its layer's visibility.
#'
#' @section A finding the engine would have hidden:
#' The engine gates some axes per tooth -- a fissure sealant on an incisor, a
#' marginal-leakage marker with no crown to leak from -- and those gates are
#' functions, deliberately not published (see the `gated` column of
#' [odontogram_axes()]). So a record carrying such a finding resolves to the
#' element here even where the engine would have drawn nothing. That is the
#' intended behaviour: the finding is in the document, and dropping it silently
#' would be a chart that disagrees with its own data.
#'
#' @param record One tooth's record, as `chart$teeth[["16"]]` gives it. `NULL`
#'   or an empty list is an uncharted tooth and resolves to the baseline.
#' @param view Which aspect to resolve: `"front"` (the buccal/labial aspect,
#'   the default) or `"occlusal"`. They differ in more than the drawing: a
#'   lingual lesion has no element on a buccal aspect, and an onlay falls back
#'   to the inlay artwork there.
#'
#' @return A data frame with one row per visible element: `id`, `opacity` (the
#'   inline opacity the render writes on it, `NA` when none) and `class` (the
#'   inline class, `NA` when none). The `opacity` and `class` are applied ON TOP
#'   of the style [tooth_geometry()] publishes for that element.
#'
#' @examples
#' chart <- odontogram_chart(list(
#'   version = "2.22", globals = list(),
#'   teeth = list(`16` = list(
#'     caries = list("caries-occlusal"), cariesSeverity = list(occlusal = 5L)
#'   ))
#' ))
#' layers <- tooth_layers(chart$teeth[["16"]])
#' layers[layers$id == "caries-occlusal", ]
#'
#' # An uncharted tooth still draws: the baseline is a sound tooth.
#' nrow(tooth_layers(NULL))
#'
#' @seealso [plot_chart()] to draw it, [render_convention()] for the rules it
#'   composes, [render_info()] for what the contract covers.
#' @export
tooth_layers <- function(record = NULL, view = c("front", "occlusal")) {
  view <- match.arg(view)
  if (is.null(record)) {
    record <- list()
  }
  if (!is.list(record)) {
    stop("`record` must be one tooth's record: a named list, or NULL.", call. = FALSE)
  }
  spec <- render_view(view)
  context <- render_context_for(spec, record)

  visible <- stats::setNames(
    context[["layers"]],
    vapply(context[["layers"]], function(l) json_scalar_chr(l[["id"]]), character(1L))
  )
  for (rule in spec[["rules"]]) {
    rule_context <- json_scalar_chr(rule[["context"]])
    if (!identical(rule_context, "any") && !identical(rule_context, json_scalar_chr(context[["id"]]))) {
      next
    }
    if (!rule_applies(rule[["axes"]], record)) {
      next
    }
    off <- unlist(rule[["off"]])
    if (length(off)) {
      visible[off] <- NULL
    }
    for (layer in rule[["on"]]) {
      visible[[json_scalar_chr(layer[["id"]])]] <- layer
    }
  }
  visible <- apply_severity(visible, record)

  data.frame(
    id = vapply(visible, function(l) json_scalar_chr(l[["id"]]), character(1L)),
    opacity = vapply(visible, function(l) json_scalar_chr(l[["opacity"]]), character(1L)),
    class = vapply(visible, function(l) json_scalar_chr(l[["class"]]), character(1L)),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

#' The colour a discoloration cause tints a crown
#'
#' The one finding with no drawing element at all: the engine repaints the
#' active crown's fill rather than switching a layer on, so nothing in
#' [tooth_layers()] would ever show it. A consumer reading only the layers would
#' draw an untinted crown and never know a cause was charted.
#'
#' @param value A `discoloration` value, as [axis_values()] gives them, or
#'   `NULL` for the whole table.
#'
#' @return A colour, or `NA` when the value tints nothing. With no argument, the
#'   whole table, named by value.
#'
#' @examples
#' discoloration_tint()
#' discoloration_tint("tetracycline")
#'
#' @seealso [tooth_layers()] for the findings that do switch an element.
#' @export
discoloration_tint <- function(value = NULL) {
  tints <- render_spec()[["tints"]][["byValue"]]
  table <- stats::setNames(
    vapply(tints, function(x) json_scalar_chr(x), character(1L)),
    names(tints)
  )
  if (is.null(value)) {
    return(table)
  }
  if (!is.character(value) || length(value) != 1L) {
    stop("`value` must be a single `discoloration` value, or NULL.", call. = FALSE)
  }
  if (!value %in% names(table)) {
    return(NA_character_)
  }
  unname(table[[value]])
}
