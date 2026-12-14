# The tidy bridge: a chart document as rectangles, at the three levels a dental
# examination is actually recorded at.
#
# Column names are the payload's own field names in snake case, by one
# mechanical rule and no hand-kept mapping table: `cariesSeverity` becomes
# `caries_severity`, `pulpDx` becomes `pulp_dx`. So every column can be traced
# back to the field it came from, and a field added to a future spec release
# arrives with a name rather than needing one invented for it.

#' A payload field name in snake case
#'
#' @param x Field names.
#' @return The same names, lower case, with an underscore before each run of
#'   capitals.
#' @noRd
camel_to_snake <- function(x) {
  tolower(gsub("([a-z0-9])([A-Z])", "\\1_\\2", x))
}

# The surfaces a tooth is charted on. The five-surface set is what caries,
# radiographic depth and direct restorations are recorded against; the gingival
# measurements have no occlusal site, which is why they are reported as NA
# there rather than as a reading of nothing.
.surfaces_five <- c("buccal", "lingual", "mesial", "distal", "occlusal")
.surfaces_four <- c("buccal", "lingual", "mesial", "distal")

# The six periodontal sites per tooth, in the order a chart is probed.
.perio_sites <- c("MB", "B", "DB", "ML", "L", "DL")

#' A chart as a data frame
#'
#' Turns a chart into a rectangle at one of the three levels a dental
#' examination is recorded at: one row per tooth, per tooth surface, or per
#' periodontal site. Site level is the one a tooth-level table cannot express at
#' all, and it is where the whole modern periodontal literature lives.
#'
#' @section What `NA` means:
#' `NA` is *not charted*, never zero and never a negative finding. The
#' distinction is load-bearing and it is the specification's, not a choice made
#' here:
#' \itemize{
#'   \item A site absent from `pd` was not probed, which is not a probing depth
#'     of 0.
#'   \item Plaque and gingival index grade 0 is never stored, because it cannot
#'     be told apart from an unexamined surface.
#'   \item A boolean axis is written only when it is charted, so its columns are
#'     `TRUE` or `NA` and never `FALSE`. For a *gated* axis -- see
#'     [odontogram_axes()] -- absence may also mean the axis did not apply to
#'     that tooth, and the document cannot tell the two apart.
#'   \item A set that is present is exhaustive, so its members are `TRUE` or
#'     `FALSE`; a set that is absent gives `NA` for every member.
#'   \item `keratinized_gingiva` is the exception the specification calls out: a
#'     stored 0 is a real measurement of 0 mm.
#' }
#' Summing or averaging these columns without deciding what an `NA` means for
#' the index being computed is the single easiest way to publish a wrong number
#' from a partial mouth.
#'
#' @param chart An [odontogram_chart()].
#' @param level `"tooth"`, `"surface"` or `"site"`.
#' @param which Which of the two charts a document carries: `"status"` (the
#'   recorded state, the default) or `"plan"` (the treatment plan). They are
#'   separate charts of the same shape, not two columns of one.
#' @param include_skip Whether to keep each axis's "nothing charted on this
#'   axis" value as a level instead of mapping it to `NA`. See [axis_factor()].
#' @param complete Whether to give a row for every tooth, surface or site in the
#'   mouth, including those the document says nothing about. The default,
#'   `TRUE`, makes what was not charted visible and makes two charts joinable;
#'   `FALSE` keeps only the teeth the document carries.
#'
#' @return A data frame. At `"tooth"` level: `tooth`, `quadrant`, `position`,
#'   one column per clinical axis (set axes expanded to one logical column per
#'   member), plus `keratinized_gingiva` and `note`. At `"surface"` level:
#'   `tooth`, `surface` and the per-surface measurements. At `"site"` level:
#'   `tooth`, `site`, `aspect`, `interdental` and the periodontal readings,
#'   including derived `cal` and `recession`.
#'
#' @examples
#' chart <- read_odontogram(paste0(
#'   '{"version":"2.22","globals":{},"teeth":{"16":{"mobility":"m2",',
#'   '"caries":["caries-occlusal"],"cariesSeverity":{"occlusal":4},',
#'   '"perio":{"pd":{"MB":5,"B":3},"gm":{"MB":2},"bop":["MB"],"sup":[]}}}}'
#' ))
#'
#' teeth <- odontogram_table(chart, "tooth", complete = FALSE)
#' teeth[, c("tooth", "mobility", "caries_occlusal")]
#'
#' odontogram_table(chart, "surface", complete = FALSE)
#'
#' sites <- odontogram_table(chart, "site", complete = FALSE)
#' sites[!is.na(sites$pd), c("site", "pd", "gm", "cal", "recession", "bop")]
#'
#' @seealso [read_odontogram()], [odontogram_axes()] for what the axis columns
#'   mean.
#' @export
odontogram_table <- function(chart,
                             level = c("tooth", "surface", "site"),
                             which = c("status", "plan"),
                             include_skip = FALSE,
                             complete = TRUE) {
  stop_if_not_chart(chart)
  level <- match.arg(level)
  which <- match.arg(which)

  records <- if (identical(which, "status")) {
    chart$teeth
  } else {
    if (is.null(chart$plan)) {
      stop(
        "this chart carries no treatment-plan chart: the engine writes `plan` ",
        "only when a plan has been started and differs from the status chart.",
        call. = FALSE
      )
    }
    chart$plan
  }

  teeth <- if (isTRUE(complete)) fdi_teeth() else intersect(fdi_teeth(), names(records))

  switch(level,
    tooth = tooth_table(records, teeth, include_skip),
    surface = surface_table(records, teeth, include_skip),
    site = site_table(records, teeth)
  )
}

#' @rdname odontogram_table
#' @param x An [odontogram_chart()].
#' @param ... Passed to [odontogram_table()].
#' @param row.names Ignored; present for compatibility with the generic.
#' @param optional Ignored; present for compatibility with the generic.
#' @export
as.data.frame.odontogram_chart <- function(x, row.names = NULL, optional = FALSE, ...) {
  odontogram_table(x, ...)
}

#' @rdname odontogram_table
#' @exportS3Method tibble::as_tibble
as_tibble.odontogram_chart <- function(x, ...) {
  tibble::as_tibble(odontogram_table(x, ...))
}

#' A value from a tooth record, or a typed missing value
#'
#' @param records The tooth map.
#' @param teeth The tooth numbers to read, in order.
#' @param path The keys to follow inside each record.
#' @param default The value to use where the path is absent.
#' @return A vector of `default`'s type, one element per tooth.
#' @noRd
pluck_teeth <- function(records, teeth, path, default) {
  vapply(teeth, function(tooth) {
    node <- records[[tooth]]
    for (key in path) {
      if (!is.list(node)) {
        return(default)
      }
      node <- node[[key]]
      if (is.null(node)) {
        return(default)
      }
    }
    if (length(node) != 1L || is.list(node)) default else node[[1L]]
  }, default, USE.NAMES = FALSE)
}

#' Whether a value is a member of a set a tooth record carries
#'
#' @param records The tooth map.
#' @param teeth The tooth numbers to read, in order.
#' @param field The set field.
#' @param value The member to look for.
#' @return `TRUE`, `FALSE`, or `NA` where the set is absent.
#' @noRd
set_member <- function(records, teeth, field, value) {
  vapply(teeth, function(tooth) {
    members <- records[[tooth]][[field]]
    if (is.null(members)) {
      # A set that was never written says nothing; a set that was written is an
      # exhaustive statement of which members are charted.
      return(NA)
    }
    value %in% unlist(members, use.names = FALSE)
  }, logical(1), USE.NAMES = FALSE)
}

#' One row per tooth
#'
#' @param records The tooth map.
#' @param teeth The tooth numbers, in chart order.
#' @param include_skip Whether to keep each axis's skip value.
#' @return A data frame.
#' @noRd
tooth_table <- function(records, teeth, include_skip) {
  out <- list(
    tooth = factor(teeth, levels = fdi_teeth()),
    quadrant = as.integer(substr(teeth, 1L, 1L)),
    position = as.integer(substr(teeth, 2L, 2L))
  )

  axes <- odontogram_axes()
  for (i in seq_len(nrow(axes))) {
    axis <- axes$axis[i]
    field <- axes$field[i]
    column <- camel_to_snake(field)
    if (identical(axes$kind[i], "boolean")) {
      # Written only when charted, so TRUE or NA and never FALSE.
      out[[column]] <- pluck_teeth(records, teeth, field, NA)
    } else if (identical(axes$kind[i], "set")) {
      for (value in axis_values(axis)$value) {
        member <- sub(paste0("^", axis, "-"), "", value)
        out[[paste0(column, "_", gsub("-", "_", member))]] <-
          set_member(records, teeth, field, value)
      }
    } else {
      out[[column]] <- axis_factor(
        pluck_teeth(records, teeth, field, NA_character_),
        axis,
        include_skip = include_skip
      )
    }
  }

  # The two per-tooth fields that are not axes.
  out$keratinized_gingiva <- as.integer(pluck_teeth(records, teeth, "kg", NA_integer_))
  out$note <- pluck_teeth(records, teeth, "note", NA_character_)

  as.data.frame(out, stringsAsFactors = FALSE)
}

#' One row per tooth surface
#'
#' @param records The tooth map.
#' @param teeth The tooth numbers, in chart order.
#' @param include_skip Whether to keep the restoration axis's skip value.
#' @return A data frame.
#' @noRd
surface_table <- function(records, teeth, include_skip) {
  key <- rep(teeth, each = length(.surfaces_five))
  surface <- rep(.surfaces_five, times = length(teeth))

  per_surface <- function(field, default, surfaces = .surfaces_five) {
    out <- rep(default, length(key))
    for (i in seq_along(key)) {
      if (surface[i] %in% surfaces) {
        out[i] <- pluck_teeth(records, key[i], c(field, surface[i]), default)
      }
    }
    out
  }

  severity <- as.integer(per_surface("cariesSeverity", NA_integer_))
  material <- per_surface("fillingSurfaceMaterials", NA_character_)

  data.frame(
    tooth = factor(key, levels = fdi_teeth()),
    surface = factor(surface, levels = .surfaces_five),
    caries = vapply(
      seq_along(key),
      function(i) set_member(records, key[i], "caries", paste0("caries-", surface[i])),
      logical(1)
    ),
    caries_severity = severity,
    # The scale the number is on is decided by the surface's filling state, not
    # by the number: ICDAS depth on an unfilled surface, a CARS score on a
    # filled one. Reporting the two in one column without saying which is which
    # is how a severity gets read as a depth it never was.
    severity_scale = factor(
      ifelse(is.na(severity), NA_character_, ifelse(is.na(material), "icdas", "cars")),
      levels = c("icdas", "cars")
    ),
    radiographic_depth = factor(
      per_surface("radiographicDepth", NA_character_),
      levels = schema_enum(c("radiographicDepth", "buccal"))
    ),
    filling_material = factor(
      material,
      levels = schema_enum(c("fillingSurfaceMaterials", "buccal"))
    ),
    filling_defect = factor(
      per_surface("fillingDefect", NA_character_),
      levels = schema_enum(c("fillingDefect", "buccal"))
    ),
    plaque = vapply(
      seq_along(key),
      function(i) {
        if (!surface[i] %in% .surfaces_four) NA else set_member(records, key[i], "plaque", surface[i])
      },
      logical(1)
    ),
    pi = as.integer(per_surface("pi", NA_integer_, .surfaces_four)),
    gi = as.integer(per_surface("gi", NA_integer_, .surfaces_four)),
    mpi = as.integer(per_surface("mpi", NA_integer_, .surfaces_four)),
    mbi = as.integer(per_surface("mbi", NA_integer_, .surfaces_four)),
    furcation = as.integer(per_surface("furcation", NA_integer_, .surfaces_four)),
    stringsAsFactors = FALSE
  )
}

#' One row per periodontal site
#'
#' @param records The tooth map.
#' @param teeth The tooth numbers, in chart order.
#' @return A data frame.
#' @noRd
site_table <- function(records, teeth) {
  key <- rep(teeth, each = length(.perio_sites))
  site <- rep(.perio_sites, times = length(teeth))

  pd <- as.integer(vapply(
    seq_along(key),
    function(i) pluck_teeth(records, key[i], c("perio", "pd", site[i]), NA_integer_),
    integer(1)
  ))
  gm_recorded <- as.integer(vapply(
    seq_along(key),
    function(i) pluck_teeth(records, key[i], c("perio", "gm", site[i]), NA_integer_),
    integer(1)
  ))
  # "Defaults to 0 for a site that has a `pd` but no `gm`" -- the specification's
  # own words. A site with no `pd` was not probed and gets no default: there is
  # nothing for the margin to be measured against.
  gm <- ifelse(!is.na(pd) & is.na(gm_recorded), 0L, gm_recorded)

  in_set <- function(field) {
    vapply(
      seq_along(key),
      function(i) {
        if (is.na(pd[i])) {
          # A site listed as bleeding but never probed is ignored: it cannot
          # bleed if it was not probed. The specification says so outright.
          return(NA)
        }
        members <- records[[key[i]]]$perio[[field]]
        site[i] %in% unlist(members, use.names = FALSE)
      },
      logical(1)
    )
  }

  data.frame(
    tooth = factor(key, levels = fdi_teeth()),
    site = factor(site, levels = .perio_sites),
    # Structural, from the site code itself: M and D sites are interproximal,
    # B and L are mid-facial and mid-oral. This is not the engine's own
    # reduction of six sites to the two figures its 2017 classification takes --
    # that reduction is not published -- so do not read it as reproducing it.
    aspect = factor(
      ifelse(grepl("L$", site), "lingual", "buccal"),
      levels = c("buccal", "lingual")
    ),
    interdental = grepl("^[MD]", site),
    pd = pd,
    gm = gm,
    # CAL is the probing depth measured from the CEJ rather than from the
    # margin, and `gm` is signed with recession positive, so the sum is the
    # attachment level. Both come straight from the margin's published sign
    # convention.
    cal = ifelse(is.na(pd), NA_integer_, pd + gm),
    recession = ifelse(is.na(gm), NA_integer_, pmax(gm, 0L)),
    bop = in_set("bop"),
    sup = in_set("sup"),
    stringsAsFactors = FALSE
  )
}

#' The enum a schema declares for a tooth field
#'
#' Factor levels for the per-surface measurements, taken from the payload
#' schema rather than retyped, for the same reason the axis vocabulary is:
#' these are clinical scales, and a scale that exists in two places diverges.
#'
#' @param path Keys under the tooth definition's properties.
#' @return A character vector of declared values.
#' @noRd
schema_enum <- function(path) {
  node <- spec_json("payload.schema.json")$`$defs`$tooth$properties
  for (key in path) {
    node <- node[[key]]
    if (is.null(node)) {
      stop(
        sprintf("the payload schema has no tooth field `%s`.", paste(path, collapse = "/")),
        call. = FALSE
      )
    }
    node <- if (is.null(node$properties)) node else node$properties
  }
  enum <- node$enum
  if (is.null(enum)) {
    stop(
      sprintf("tooth field `%s` declares no enum.", paste(path, collapse = "/")),
      call. = FALSE
    )
  }
  unlist(enum, use.names = FALSE)
}
