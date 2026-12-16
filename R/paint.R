# Resolving the published paint.
#
# `spec/geometry/` deliberately does NOT flatten paint: a fill is published as
# the engine writes it, which is usually a `var(--odon-token, #fallback)` custom
# property and sometimes a `url(#id)` reference to a gradient under the
# template's own `paints`. That is what lets a consumer theme a chart the way
# the engine's hosts do, and it is why this file exists: `grid` has no notion of
# a custom property, so the cascade has to be resolved here, once, against a
# table of token values.
#
# The table of DEFAULTS is not retyped either. Every token's fallback is written
# beside it in the artwork, so the defaults are read back out of the geometry --
# which means a colour the engine changes arrives here by re-vendoring and not
# by anyone remembering to edit a list.

#' The artwork's own colour tokens
#'
#' Every themable colour in the reference drawings is published as a CSS custom
#' property with its default written beside it -- `var(--odon-tooth-body,
#' #ebebeb)`. This reads that table back out of the vendored geometry: one row
#' per token, with the default the artwork carries.
#'
#' Pass a named vector of replacements as the `tokens` argument of
#' [plot_chart()] to re-colour a chart. The names are the token names with or
#' without the `--odon-` prefix.
#'
#' @details
#' A `default` is occasionally another token rather than a colour -- the dentin
#' core defers to the tooth body, so re-colouring the body re-colours both
#' unless the dentin is overridden too. The deferral is kept as written here
#' rather than followed, because flattening it would hide that it exists.
#'
#' @return A data frame with `token` (without the `--odon-` prefix), `default`
#'   (the colour the artwork falls back to, or the token it defers to) and
#'   `uses` (how many published shapes reference it).
#'
#' @examples
#' tokens <- odontogram_tokens()
#' nrow(tokens)
#' head(tokens[order(-tokens$uses), ], 5)
#'
#' @seealso [plot_chart()], whose `tokens` argument takes overrides for these.
#' @export
odontogram_tokens <- function() {
  cached <- .spec_cache[["paint_tokens"]]
  if (!is.null(cached)) {
    return(cached)
  }
  values <- character()
  for (template in geometry_object()$templates) {
    for (shape in template$shapes) {
      values <- c(values, unlist(shape$style, use.names = FALSE))
    }
  }
  found <- regmatches(values, gregexpr("--odon-[a-z0-9-]+", values))
  tokens <- sub("^--odon-", "", unlist(found, use.names = FALSE))
  counts <- table(tokens)

  # The default is whatever stands after the comma in the FIRST declaration that
  # names the token. A token may defer to another one
  # (`var(--odon-tooth-dentin, var(--odon-tooth-body, #ebebeb))`), which is kept
  # as written rather than followed here -- `resolve_paint()` follows it, and
  # flattening it in the table would hide that the deferral exists.
  defaults <- vapply(names(counts), function(token) {
    pattern <- paste0("var\\(--odon-", token, ",\\s*")
    hit <- grep(pattern, values, value = TRUE)
    if (length(hit) == 0L) {
      return(NA_character_)
    }
    token_default_of(hit[[1L]], token)
  }, character(1L), USE.NAMES = FALSE)

  table <- data.frame(
    token = names(counts),
    default = defaults,
    uses = as.integer(counts),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
  table <- table[order(table$token), ]
  rownames(table) <- NULL
  assign("paint_tokens", table, envir = .spec_cache)
  table
}

#' The fallback written beside one token in one declaration
#'
#' Matching parentheses rather than a regular expression, because the fallback
#' may itself be a `var()` call and a lazy pattern stops at its closing bracket.
#'
#' @param declaration A style value mentioning the token.
#' @param token The token name, without the prefix.
#' @return The fallback as written, or `NA`.
#' @noRd
token_default_of <- function(declaration, token) {
  opening <- paste0("var(--odon-", token, ",")
  at <- regexpr(opening, declaration, fixed = TRUE)
  if (at < 0L) {
    return(NA_character_)
  }
  rest <- substring(declaration, at + nchar(opening))
  depth <- 0L
  chars <- strsplit(rest, "", fixed = TRUE)[[1L]]
  for (i in seq_along(chars)) {
    if (chars[[i]] == "(") depth <- depth + 1L
    if (chars[[i]] == ")") {
      if (depth == 0L) {
        return(trimws(paste(chars[seq_len(i - 1L)], collapse = "")))
      }
      depth <- depth - 1L
    }
  }
  NA_character_
}

#' Resolve one published paint value to a colour
#'
#' @param value A `fill` or `stroke` as the geometry publishes it.
#' @param tokens A named character vector of token overrides.
#' @param paints The template's `paints`, for a `url(#id)` reference.
#' @param depth Recursion guard for a token that defers to another.
#' @return A colour, or `NA` for `none` and for anything unresolvable.
#' @noRd
resolve_paint <- function(value, tokens = character(), paints = list(), depth = 0L) {
  value <- json_scalar_chr(value)
  if (is.na(value) || identical(value, "none") || identical(value, "transparent")) {
    return(NA_character_)
  }
  if (depth > 8L) {
    # A token deferring to itself would otherwise spin. The artwork has no such
    # cycle; the guard is here so a future one fails visibly as an unpainted
    # shape rather than as a hung plot.
    return(NA_character_)
  }
  if (startsWith(value, "url(")) {
    return(gradient_colour(sub("^url\\(#(.*)\\)$", "\\1", value), paints, tokens, depth))
  }
  if (startsWith(value, "var(")) {
    token <- sub("^var\\(--odon-([a-z0-9-]+).*$", "\\1", value)
    if (token %in% names(tokens) && !is.na(tokens[[token]])) {
      return(tokens[[token]])
    }
    return(resolve_paint(token_default_of(value, token), tokens, paints, depth + 1L))
  }
  value
}

#' A flat colour for a gradient fill
#'
#' `grid` can draw a real gradient, but only on a device that supports patterns
#' and only at the cost of a fill that silently disappears on one that does not.
#' A gradient on a tooth is shading, not information: averaging its stops gives
#' the flat colour closest to it and draws the same on every device.
#' [tooth_geometry()] publishes the gradient itself for a consumer that wants
#' more.
#'
#' @param id The gradient's id.
#' @param paints The template's `paints`.
#' @param tokens Token overrides.
#' @param depth The caller's recursion depth.
#' @return A colour, or `NA` when the gradient is not resolvable.
#' @noRd
gradient_colour <- function(id, paints, tokens = character(), depth = 0L) {
  paint <- paints[[id]]
  if (is.null(paint) || length(paint$stops) == 0L) {
    return(NA_character_)
  }
  # A stop colour is themable in its own right -- the occlusal shading gradients
  # are built from `var(--odon-tooth-occlusal-*)` -- so each stop goes back
  # through the same resolver rather than being read as a literal.
  colours <- vapply(paint$stops, function(s) {
    resolve_paint(s[["stop-color"]], tokens, paints, depth + 1L)
  }, character(1L))
  colours <- colours[!is.na(colours)]
  if (length(colours) == 0L) {
    return(NA_character_)
  }
  rgb <- grDevices::col2rgb(colours)
  grDevices::rgb(
    mean(rgb["red", ]), mean(rgb["green", ]), mean(rgb["blue", ]),
    maxColorValue = 255
  )
}

#' Normalise a user's token overrides
#'
#' @param tokens A named character vector, with or without the `--odon-` prefix.
#' @return The same vector, named without the prefix.
#' @noRd
normalise_tokens <- function(tokens) {
  if (is.null(tokens) || length(tokens) == 0L) {
    return(character())
  }
  if (is.null(names(tokens)) || any(!nzchar(names(tokens)))) {
    stop(
      "`tokens` must be a NAMED vector of colours -- see `odontogram_tokens()` ",
      "for the names.",
      call. = FALSE
    )
  }
  tokens <- stats::setNames(as.character(tokens), sub("^--odon-", "", names(tokens)))
  unknown <- setdiff(names(tokens), odontogram_tokens()$token)
  if (length(unknown)) {
    stop(
      sprintf(
        "not colour tokens of the reference artwork: %s.\nSee `odontogram_tokens()$token`.",
        paste(unknown, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  tokens
}

#' The stroke width a style declares, in template units
#'
#' Published as `.8px`, `2px` or a `var()` default. The `px` is the SVG user
#' unit, which IS the template unit -- the drawings carry no `transform` on the
#' root -- so the number is usable as it stands once the token is resolved.
#'
#' @param value The `stroke-width` declaration, possibly `NULL`.
#' @param tokens Token overrides.
#' @return A width in template units; 1 when none is declared, as SVG specifies.
#' @noRd
stroke_width_of <- function(value, tokens = character()) {
  value <- json_scalar_chr(value)
  if (is.na(value)) {
    return(1)
  }
  if (startsWith(value, "var(")) {
    token <- sub("^var\\(--odon-([a-z0-9-]+).*$", "\\1", value)
    value <- if (token %in% names(tokens) && !is.na(tokens[[token]])) {
      as.character(tokens[[token]])
    } else {
      token_default_of(value, token)
    }
  }
  width <- suppressWarnings(as.numeric(sub("px$", "", value)))
  if (is.na(width)) 1 else width
}
