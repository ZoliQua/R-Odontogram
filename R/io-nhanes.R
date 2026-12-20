# Reading the NHANES periodontal files.
#
# SOURCED, from the CDC's own codebooks -- OHXPER_H (2013-2014) and OHXPERIO
# (1999-2000) at wwwn.cdc.gov -- read directly rather than from a description
# of them:
#
#   * Variable names are OHX or OHD, then a two-digit tooth code, then the
#     measure (CJ, PC or LA), then one site letter. OHX02PCM carries "LOA: Max
#     R(2M) MdF FGM-sulcus(mm)": tooth 02, pocket depth, mid-facial.
#   * PC is FGM-to-sulcus, the pocket depth. CJ is FGM-to-CEJ. LA is the
#     "calculated AL", the attachment level the file computes itself.
#   * Site letters, from the 2013 labels: D = disto-facial, M = mid-facial,
#     S = mesio-facial, P = disto-lingual, L = mid-lingual, A = mesio-lingual.
#     NHANES writes "facial" where this package writes buccal.
#   * The 1999-2004 files carry only M and S, two sites per tooth. The
#     2009-2014 files carry all six: "a full periodontal examination of all
#     teeth and six sites".
#   * Tooth codes run 02-15 and 18-31. Codes 01, 16, 17 and 32 never appear,
#     so third molars are absent and 28 teeth are coded. The labels fix the
#     numbering: OHX02 is "Max R(2M)", OHX08 "Max R(CI)", OHX09 "Max L(CI)",
#     OHX31 "Mnd R(2M)" -- universal 1-32, and the FDI mapping below is read
#     off those labels rather than assumed.
#   * SEQN is the participant identifier on every file.
#   * The 1999 file's hard edit allows a pocket depth of 0 to 12, with 99 for
#     "cannot be assessed".
#
# WHY LA IS USED AND CJ IS NOT. The attachment level could be derived here as
# PC - CJ, and for most sites the codebook says exactly that. For the distal
# sites it states the subtraction the other way round, CJ - PC. One of those is
# a documentation error, and this file is in no position to decide which. So
# the file's own LA is taken as authoritative and the chart's gingival margin
# is set to LA - PC, which makes the package's `cal = pd + gm` reproduce
# NHANES's own attachment level exactly, whatever convention produced it. The
# CJ columns are not discarded: `read_nhanes()` reports, per site letter, how
# often LA disagrees with PC - CJ, so the anomaly shows up as counted data
# instead of being guessed at.
#
# AN INCOMPATIBILITY THAT CANNOT BE PAPERED OVER. The published payload schema
# gives `pd` a minimum of 1 mm: the engine never charts a sulcus of zero.
# NHANES does, and its own hard edit permits it. A zero therefore cannot be
# written into a conforming chart, and both ways out lose something real.
# Dropping the site turns a healthy measured site into an unexamined one, which
# is the one substitution this package exists to refuse; writing 1 mm invents a
# millimetre that nobody measured and biases every mean upward. So the choice
# is the caller's, the default is the one that cannot be mistaken for a
# measurement, and the count is reported either way.
#
# NOT VERIFIED AGAINST A REAL FILE. This reader has been built and tested
# against the documented naming convention, with fixtures written in SAS
# transport format, and not against a downloaded NHANES release. The convention
# is quoted above from the codebooks; the data have not been seen. Anyone
# running it on a real cycle should read the `disagreements` and `dropped`
# tables before trusting the charts.

# Universal 1-32 to FDI, read off the codebook's own tooth labels.
.nhanes_fdi <- c(
  "01" = "18", "02" = "17", "03" = "16", "04" = "15", "05" = "14",
  "06" = "13", "07" = "12", "08" = "11", "09" = "21", "10" = "22",
  "11" = "23", "12" = "24", "13" = "25", "14" = "26", "15" = "27",
  "16" = "28", "17" = "38", "18" = "37", "19" = "36", "20" = "35",
  "21" = "34", "22" = "33", "23" = "32", "24" = "31", "25" = "41",
  "26" = "42", "27" = "43", "28" = "44", "29" = "45", "30" = "46",
  "31" = "47", "32" = "48"
)

# NHANES site letters to the chart's site codes. "Facial" is this package's
# buccal.
.nhanes_sites <- c(
  S = "MB", M = "B", D = "DB", A = "ML", L = "L", P = "DL"
)

# The documented sentinel for a site that could not be assessed.
.nhanes_not_assessed <- 99

#' The NHANES tooth numbering, and what it is in FDI
#'
#' NHANES codes teeth by the universal system, 1 to 32, and names them in its
#' variable labels. This is that mapping, as data.
#'
#' @section Which codes a periodontal file actually uses:
#' Codes 1, 16, 17 and 32 -- the third molars -- do not appear in the
#' periodontal files at all, which code 28 teeth. They are listed here because
#' the mapping is of the numbering system, not of one file.
#'
#' @return A data frame of `universal` (two-digit, as the variable names write
#'   it), `fdi`, and `arch` and `side` read from the FDI quadrant.
#' @seealso [read_nhanes()], which uses it, and [fdi_teeth()] for the chart's
#'   own tooth order.
#' @export
#' @examples
#' head(nhanes_teeth())
nhanes_teeth <- function() {
  fdi <- unname(.nhanes_fdi)
  quadrant <- as.integer(substr(fdi, 1L, 1L))
  data.frame(
    universal = names(.nhanes_fdi),
    fdi = fdi,
    arch = ifelse(quadrant <= 2L, "maxillary", "mandibular"),
    side = ifelse(quadrant %in% c(1L, 4L), "right", "left"),
    stringsAsFactors = FALSE
  )
}

#' Split NHANES periodontal column names into tooth, measure and site
#' @noRd
nhanes_perio_columns <- function(columns) {
  pattern <- "^OH[XD]([0-9]{2})(CJ|PC|LA)([DMSPLA])$"
  matched <- grepl(pattern, columns)
  if (!any(matched)) {
    return(NULL)
  }
  names <- columns[matched]
  data.frame(
    column = names,
    universal = sub(pattern, "\\1", names),
    measure = sub(pattern, "\\2", names),
    letter = sub(pattern, "\\3", names),
    stringsAsFactors = FALSE
  )
}

#' Long-format NHANES readings, one row per participant, tooth and site
#' @noRd
nhanes_long <- function(data, columns) {
  pieces <- lapply(seq_len(nrow(columns)), function(i) {
    value <- data[[columns$column[i]]]
    value[!is.finite(value) | value == .nhanes_not_assessed] <- NA_real_
    data.frame(
      seqn = as.character(data$SEQN),
      universal = columns$universal[i],
      letter = columns$letter[i],
      measure = columns$measure[i],
      value = as.numeric(value),
      stringsAsFactors = FALSE
    )
  })
  long <- do.call(rbind, pieces)
  wide <- stats::reshape(
    long, direction = "wide", idvar = c("seqn", "universal", "letter"),
    timevar = "measure", v.names = "value"
  )
  names(wide) <- sub("^value\\.", "", names(wide))
  for (measure in c("PC", "CJ", "LA")) {
    if (!measure %in% names(wide)) wide[[measure]] <- NA_real_
  }
  wide$fdi <- unname(.nhanes_fdi[wide$universal])
  wide$site <- unname(.nhanes_sites[wide$letter])
  wide[!is.na(wide$fdi) & !is.na(wide$site), , drop = FALSE]
}

#' Read the NHANES periodontal examination into charts
#'
#' Turns an NHANES periodontal file into one [odontogram_chart()] per
#' participant, so that every index, drawing and clustered model in this
#' package can run on a nationally representative sample rather than on one
#' clinic's records.
#'
#' @section What it maps, and what it leaves alone:
#' Pocket depth from `PC`, and the gingival margin from `LA - PC` so that this
#' package's `cal = pd + gm` reproduces NHANES's own calculated attachment
#' level exactly. Nothing else: the periodontal files carry no caries, no
#' restorations and no tooth status, so the charts hold periodontal readings
#' and nothing more. A tooth absent from the file is absent from the chart, not
#' present and healthy.
#'
#' @section Why not derive attachment loss from `CJ`:
#' Because the codebook contradicts itself about the sign. For most sites it
#' gives the calculated attachment level as the sulcus measurement minus the
#' CEJ measurement; for the distal sites it states the subtraction the other
#' way round. One of those is a documentation error and this function cannot
#' tell which, so it uses the file's own `LA` and reports, per site letter, how
#' often `LA` disagrees with `PC - CJ`. Read `disagreements` before drawing
#' conclusions about the distal sites of any cycle.
#'
#' @section A sulcus of zero, which the schema forbids:
#' The published payload schema gives `pd` a minimum of 1 mm, and NHANES
#' records 0. Neither way out is free. `zero_depth = "drop"`, the default,
#' leaves those sites out of the chart, where they read as unexamined --
#' understating how much of the mouth was measured. `zero_depth = "as_one"`
#' writes 1 mm, which is a millimetre nobody measured and biases every depth
#' and attachment mean upward. The count is in `dropped` either way, so the
#' effect of the choice is visible rather than assumed. There is no third
#' option: a conforming chart cannot carry the zero.
#'
#' @section What is not filtered:
#' Participants excluded from the examination, or examined partially, are
#' carried through as the file records them. `OHDPDSTS` and `OHASCST4` (the
#' periodontal status codes) and `OHDEXCLU` (medical exclusion) are reported in
#' `status` when present and are not applied, because which participants belong
#' in an analysis is the analyst's decision and depends on the question.
#' NHANES also requires its survey weights for any population estimate; this
#' function does not supply them and no index in this package applies them.
#'
#' @section Not verified against a released file:
#' This reader was written against the CDC codebooks' documented naming
#' convention and tested against fixtures in SAS transport format. It has not
#' been run on a downloaded NHANES cycle. The convention is quoted in the file
#' header; the data themselves have not been seen here.
#'
#' @param x A path to an NHANES periodontal `.XPT` file, or a data frame
#'   already read from one.
#' @param zero_depth What to do with a pocket depth of 0, which the payload
#'   schema cannot represent: `"drop"` the site, or write it `"as_one"`
#'   millimetre.
#' @param validate Passed to [odontogram_chart()].
#'
#' @return A list with:
#'   \describe{
#'     \item{`charts`}{A named list of charts, keyed by `SEQN`.}
#'     \item{`sites`}{One row per participant, tooth and site, as read.}
#'     \item{`dropped`}{Counts of sites left out, by reason.}
#'     \item{`disagreements`}{Per site letter, how often `LA` differs from
#'       `PC - CJ`, and the mean signed difference.}
#'     \item{`status`}{The examination-status columns the file carried.}
#'   }
#' @seealso [read_odontogram()] for the engine's own document,
#'   [design_effect()] for the clustering such a cohort carries, and
#'   [partial_mouth()] for comparing NHANES's protocols with each other.
#' @export
#' @examples
#' # A fixture in the documented naming convention: one participant, tooth 03
#' # (FDI 16), mid-facial, 4 mm pocket with 2 mm of attachment loss.
#' frame <- data.frame(
#'   SEQN = 1001, OHX03PCM = 4, OHX03LAM = 2, OHX03CJM = 2
#' )
#' read <- read_nhanes(frame)
#' names(read$charts)
#' odontogram_table(read$charts[["1001"]], level = "site")[1:3, 1:7]
read_nhanes <- function(x, zero_depth = c("drop", "as_one"),
                        validate = c("warn", "none", "error")) {
  zero_depth <- match.arg(zero_depth)
  validate <- match.arg(validate)

  data <- if (is.data.frame(x)) {
    x
  } else if (is.character(x) && length(x) == 1L) {
    if (!requireNamespace("foreign", quietly = TRUE)) {
      stop(
        "Reading a `.XPT` file needs the `foreign` package, which ships with ",
        "R. Pass an already-read data frame instead.",
        call. = FALSE
      )
    }
    as.data.frame(foreign::read.xport(x))
  } else {
    stop("`x` must be a path to a `.XPT` file or a data frame.", call. = FALSE)
  }

  if (!"SEQN" %in% names(data)) {
    stop(
      "No `SEQN` column. Every NHANES file identifies participants by SEQN; ",
      "without it the rows cannot be told apart.",
      call. = FALSE
    )
  }
  columns <- nhanes_perio_columns(names(data))
  if (is.null(columns)) {
    stop(
      "No NHANES periodontal columns found. They are named like `OHX03PCM` ",
      "or `OHD03PCM`: a tooth code, a measure (CJ, PC or LA) and a site ",
      "letter. Is this the periodontal file rather than the dentition one?",
      call. = FALSE
    )
  }

  sites <- nhanes_long(data, columns)

  # Everything the chart cannot carry, counted by reason rather than silently
  # skipped. `pd` is what makes a site charted, so a site without one is not a
  # site at all.
  no_depth <- is.na(sites$PC)
  zero <- !no_depth & sites$PC == 0
  if (identical(zero_depth, "as_one")) {
    sites$PC[zero] <- 1
  }
  usable <- !no_depth & !(zero & identical(zero_depth, "drop"))
  sites$gm <- sites$LA - sites$PC
  out_of_range <- usable & (
    sites$PC < 1 | sites$PC > 15 |
      (!is.na(sites$gm) & (sites$gm < -10 | sites$gm > 20))
  )
  usable <- usable & !out_of_range
  sites$charted <- usable

  dropped <- data.frame(
    reason = c("no pocket depth recorded",
               "pocket depth of 0, which the schema forbids",
               "outside the schema's millimetre bounds"),
    sites = c(sum(no_depth),
              if (identical(zero_depth, "drop")) sum(zero) else 0L,
              sum(out_of_range)),
    stringsAsFactors = FALSE
  )

  # Where the file's own attachment level parts company with PC - CJ. This is
  # a measurement of the codebook's contradiction, not a correction of it.
  comparable <- !is.na(sites$LA) & !is.na(sites$CJ) & !is.na(sites$PC)
  difference <- sites$LA - (sites$PC - sites$CJ)
  letters_seen <- sort(unique(sites$letter))
  disagreements <- data.frame(
    letter = letters_seen,
    site = unname(.nhanes_sites[letters_seen]),
    comparable = vapply(letters_seen, function(l)
      sum(comparable & sites$letter == l), integer(1), USE.NAMES = FALSE),
    disagreeing = vapply(letters_seen, function(l)
      sum(comparable & sites$letter == l & difference != 0), integer(1),
      USE.NAMES = FALSE),
    mean_difference = vapply(letters_seen, function(l) {
      pick <- comparable & sites$letter == l
      if (!any(pick)) NA_real_ else mean(difference[pick])
    }, numeric(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )

  charted <- sites[sites$charted, , drop = FALSE]
  charts <- lapply(split(charted, charted$seqn), function(rows) {
    teeth <- lapply(split(rows, rows$fdi), function(tooth_rows) {
      perio <- list(pd = stats::setNames(
        as.list(as.integer(tooth_rows$PC)), tooth_rows$site
      ))
      margins <- tooth_rows[!is.na(tooth_rows$gm), , drop = FALSE]
      if (nrow(margins) > 0L) {
        perio$gm <- stats::setNames(
          as.list(as.integer(margins$gm)), margins$site
        )
      }
      list(perio = perio)
    })
    odontogram_chart(
      list(version = spec_info()$contract$payloadVersion, globals = list(),
           teeth = teeth),
      validate = validate
    )
  })

  status_columns <- intersect(
    c("OHDEXSTS", "OHDPDSTS", "OHDEXCLU", "OHAEXSTS", "OHASCST4"), names(data)
  )
  status <- if (length(status_columns) > 0L) {
    cbind(
      data.frame(seqn = as.character(data$SEQN), stringsAsFactors = FALSE),
      data[status_columns]
    )
  } else {
    NULL
  }

  list(
    charts = charts,
    sites = sites,
    dropped = dropped,
    disagreements = disagreements,
    status = status
  )
}
