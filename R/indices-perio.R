# The periodontal indices.
#
# Three kinds, and the difference matters when reading a result.
#
# MEASURED: %BOP, the plaque control record, PI, GI, mPI and mBI are counts over
# what the examiner recorded. Their denominator is the examination, so an
# unexamined mouth gives NA and never 0.
#
# DERIVED: the CDC/AAP case definition and the Cairo recession type are rules
# applied to measurements. They are implemented from their source publications,
# not from the engine, so they say what the literature says rather than what one
# implementation happens to do.
#
# AUTHORED: the Miller class and the peri-implant status are clinician judgments
# the chart stores. They are reported, not recomputed -- the 2018 peri-implant
# definitions need radiographic bone level over time, which no chart holds.

#' The per-site periodontal measurements of a mouth
#'
#' One row per charted site. The site-level view the per-tooth reduction in
#' [perio_classification()] cannot give: a case definition that counts SITES,
#' and requires them to be on different teeth, needs both the site and the tooth
#' it is on.
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars are in scope.
#' @return A data frame with `tooth`, `site`, `pd`, `gm`, `cal`, `bop` and
#'   `interproximal`. Zero rows when nothing is charted.
#' @noRd
perio_sites_table <- function(chart, third_molars = TRUE) {
  reduction <- perio_spec()[["reduction"]]
  sites <- unlist(reduction[["sites"]], use.names = FALSE)
  interdental <- unlist(reduction[["interdentalSites"]], use.names = FALSE)
  absent <- unlist(reduction[["presentSelections"]][["absent"]], use.names = FALSE)

  rows <- list()
  for (tooth in names(chart$teeth)) {
    if (!third_molars && is_third_molar(tooth)) next
    record <- chart$teeth[[tooth]]
    if (!is.list(record)) next
    selection <- json_scalar_chr(record[["toothSelection"]])
    if (!is.na(selection) && selection %in% absent) next

    perio <- record[["perio"]]
    if (!is.list(perio)) next
    pd <- perio[["pd"]]
    gm <- perio[["gm"]]
    bleeding <- unlist(perio[["bop"]], use.names = FALSE)
    bleeding <- bleeding[is.character(bleeding)]

    for (site in sites) {
      depth <- json_scalar_num(if (is.list(pd)) pd[[site]] else NULL)
      if (!is.finite(depth)) next
      margin <- json_scalar_num(if (is.list(gm)) gm[[site]] else NULL)
      if (!is.finite(margin)) margin <- 0
      rows[[length(rows) + 1L]] <- data.frame(
        tooth = tooth, site = site, pd = depth, gm = margin,
        cal = depth + margin, bop = site %in% bleeding,
        interproximal = site %in% interdental,
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0L) {
    return(data.frame(
      tooth = character(0L), site = character(0L), pd = numeric(0L),
      gm = numeric(0L), cal = numeric(0L), bop = logical(0L),
      interproximal = logical(0L), stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, rows)
}

#' Whether a criterion is met at sites on at least two different teeth
#'
#' "Not on the same tooth" is doing real work in the CDC/AAP definitions: two
#' deep sites on one molar are one lesion, and the definitions are about a
#' disease affecting a mouth.
#'
#' @param sites The site table, already filtered to the qualifying sites.
#' @param n The number of distinct teeth required.
#' @return `TRUE` when the sites fall on at least `n` teeth.
#' @noRd
on_distinct_teeth <- function(sites, n = 2L) {
  length(unique(sites$tooth)) >= n
}

#' Whole-mouth bleeding on probing
#'
#' The share of charted sites that bled (Ainamo & Bay 1975). Bleeding recorded
#' on a site with no probing depth is counted in neither the numerator nor the
#' denominator: it is a mark on a site nobody probed.
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars are in scope.
#'
#' @return A named numeric vector: `bop_percent`, `bleeding` and `charted`.
#'   `bop_percent` is `NA` when no site is charted -- an unexamined mouth has
#'   not been found free of bleeding.
#'
#' @references
#' Ainamo J, Bay I (1975). Problems and proposals for recording gingivitis and
#' plaque. *International Dental Journal* 25(4), 229-235.
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"perio":{"pd":{"MB":3,"B":3,"DB":4},"bop":["MB"]}}}}'
#' )
#' bop_percent(chart)
#'
#' @seealso [perio_classification()], whose gingivitis threshold is this number.
#' @export
bop_percent <- function(chart, third_molars = TRUE) {
  stop_if_not_chart(chart)
  sites <- perio_sites_table(chart, third_molars)
  if (nrow(sites) == 0L) {
    return(c(bop_percent = NA_real_, bleeding = 0, charted = 0))
  }
  bleeding <- sum(sites$bop)
  c(
    bop_percent = round_half_up(bleeding / nrow(sites) * 1000) / 10,
    bleeding = as.numeric(bleeding),
    charted = as.numeric(nrow(sites))
  )
}

#' The CDC/AAP surveillance case definition
#'
#' The case definition used for population surveillance of periodontitis in the
#' United States (Page & Eke 2007; Eke et al. 2012). It is a different
#' instrument from the 2017 classification in [perio_classification()]: it sorts
#' a mouth into none, mild, moderate or severe for counting a population, and
#' says nothing about stage, grade or rate of progression.
#'
#' @section The criteria:
#' All of them count INTERPROXIMAL sites only -- the four approximal sites, not
#' the mid-buccal or mid-lingual -- and all require the qualifying sites to be
#' on different teeth, because two deep sites on one molar are one lesion.
#'
#' * **Severe**: two or more interproximal sites with CAL of 6 mm or more, on
#'   different teeth, AND at least one interproximal site with a probing depth
#'   of 5 mm or more.
#' * **Moderate**: two or more interproximal sites with CAL of 4 mm or more, on
#'   different teeth, OR two or more interproximal sites with a probing depth of
#'   5 mm or more, on different teeth.
#' * **Mild**: two or more interproximal sites with CAL of 3 mm or more, on
#'   different teeth, AND either two or more interproximal sites with a probing
#'   depth of 4 mm or more on different teeth, or one site with a probing depth
#'   of 5 mm or more.
#'
#' They are applied in that order and the first match wins, so a mouth meeting
#' the severe criteria is severe and is not also counted as moderate.
#'
#' @section Third molars:
#' The NHANES protocol the definitions were validated against examines all teeth
#' EXCEPT the third molars, so they are excluded by default here. Include them
#' with `third_molars = TRUE` if your protocol did.
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars are in scope. `FALSE` by default --
#'   see above.
#'
#' @return A list: `case`, one of `"none"`, `"mild"`, `"moderate"` or
#'   `"severe"`; `criteria`, the logical tests behind it; and `sites_charted`.
#'   `case` is `NA` when no site is charted at all.
#'
#' @references
#' Page RC, Eke PI (2007). Case definitions for use in population-based
#' surveillance of periodontitis. *Journal of Periodontology* 78(7s),
#' 1387-1399. \doi{10.1902/jop.2007.060264}
#'
#' Eke PI, Page RC, Wei L, Thornton-Evans G, Genco RJ (2012). Update of the case
#' definitions for population-based surveillance of periodontitis. *Journal of
#' Periodontology* 83(12), 1449-1454. \doi{10.1902/jop.2012.110664}
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"perio":{"pd":{"MB":6},"gm":{"MB":1}}},
#'      "26":{"perio":{"pd":{"MB":6},"gm":{"MB":1}}}}}'
#' )
#' cdc_aap_case(chart)
#'
#' @seealso [perio_classification()] for the 2017 World Workshop staging, which
#'   answers a different question.
#' @export
cdc_aap_case <- function(chart, third_molars = FALSE) {
  stop_if_not_chart(chart)
  sites <- perio_sites_table(chart, third_molars)
  interproximal <- sites[sites$interproximal, , drop = FALSE]

  if (nrow(sites) == 0L) {
    return(list(case = NA_character_, criteria = NULL, sites_charted = 0L))
  }

  cal_at <- function(mm) on_distinct_teeth(interproximal[interproximal$cal >= mm, , drop = FALSE])
  pd_at <- function(mm) on_distinct_teeth(interproximal[interproximal$pd >= mm, , drop = FALSE])

  criteria <- c(
    cal_6_two_teeth = cal_at(6),
    pd_5_any = any(interproximal$pd >= 5),
    cal_4_two_teeth = cal_at(4),
    pd_5_two_teeth = pd_at(5),
    cal_3_two_teeth = cal_at(3),
    pd_4_two_teeth = pd_at(4)
  )

  case <- if (criteria[["cal_6_two_teeth"]] && criteria[["pd_5_any"]]) {
    "severe"
  } else if (criteria[["cal_4_two_teeth"]] || criteria[["pd_5_two_teeth"]]) {
    "moderate"
  } else if (criteria[["cal_3_two_teeth"]] &&
    (criteria[["pd_4_two_teeth"]] || criteria[["pd_5_any"]])) {
    "mild"
  } else {
    "none"
  }

  list(case = case, criteria = criteria, sites_charted = nrow(sites))
}

#' The O'Leary plaque control record
#'
#' The share of available tooth surfaces carrying plaque (O'Leary, Drake &
#' Naylor 1972). Four surfaces per tooth -- mesial, distal, buccal and lingual
#' -- over every present tooth, which is what makes it a control record: the
#' denominator is the whole mouth the patient has to clean, not the part the
#' examiner happened to mark.
#'
#' A score at or below 10% is the conventional target for a patient in
#' maintenance.
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars are in scope.
#'
#' @return A named numeric vector: `plaque_percent`, `surfaces_with_plaque` and
#'   `surfaces_available`. `NA` when the mouth has no present tooth.
#'
#' @references
#' O'Leary TJ, Drake RB, Naylor JE (1972). The plaque control record. *Journal
#' of Periodontology* 43(1), 38. \doi{10.1902/jop.1972.43.1.38}
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{"16":{"plaque":["mesial","buccal"]}}}'
#' )
#' plaque_control_record(chart)
#'
#' @seealso [plaque_index()] for the graded Silness-Löe index over the same
#'   surfaces.
#' @export
plaque_control_record <- function(chart, third_molars = TRUE) {
  stop_if_not_chart(chart)
  present <- present_teeth(chart, third_molars)
  if (length(present) == 0L) {
    return(c(plaque_percent = NA_real_, surfaces_with_plaque = 0, surfaces_available = 0))
  }
  with_plaque <- 0L
  for (tooth in present) {
    surfaces <- unlist(chart$teeth[[tooth]][["plaque"]], use.names = FALSE)
    surfaces <- surfaces[is.character(surfaces)]
    with_plaque <- with_plaque + length(intersect(surfaces, .plaque_surfaces))
  }
  available <- length(present) * length(.plaque_surfaces)
  c(
    plaque_percent = with_plaque / available * 100,
    surfaces_with_plaque = as.numeric(with_plaque),
    surfaces_available = as.numeric(available)
  )
}

#' The present teeth of a chart
#'
#' Present for a periodontal index means a tooth that is there to be examined.
#' An implant is excluded: it has no periodontium, and the indices that do apply
#' to it are the Mombelli pair, which are reported separately.
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars are in scope.
#' @return The FDI keys of the present teeth.
#' @noRd
present_teeth <- function(chart, third_molars = TRUE) {
  teeth <- fdi_teeth()
  if (!third_molars) {
    teeth <- teeth[!is_third_molar(teeth)]
  }
  # The absent set is READ from the published reduction rather than retyped:
  # it is the same judgment the 2017 classification's extent denominator makes,
  # and the two must not be able to disagree. Only `none` and `implant` are
  # absent -- an extraction socket and an unerupted tooth are present positions.
  absent <- unlist(perio_spec()[["reduction"]][["presentSelections"]][["absent"]],
    use.names = FALSE
  )
  Filter(function(tooth) {
    record <- chart$teeth[[tooth]]
    selection <- if (is.list(record)) json_scalar_chr(record[["toothSelection"]]) else NA_character_
    is.na(selection) || !(selection %in% absent)
  }, teeth)
}

#' A graded per-surface index, averaged over the surfaces that were graded
#'
#' The mean is over GRADED surfaces, not over every surface in the mouth. A
#' surface the examiner did not grade is unknown, and treating it as a 0 would
#' report an absence of disease where there is an absence of data. The chart
#' records a grade of 0 by not storing it, so a true 0 and a missing grade are
#' not distinguishable -- which is why the count of graded surfaces is returned
#' beside the mean rather than left for the caller to assume.
#'
#' @param chart An [odontogram_chart()].
#' @param field The record field holding the grade map.
#' @param implants Whether to look at implants (`TRUE`) or at natural teeth.
#' @param third_molars Whether third molars are in scope.
#' @return A named numeric vector: `mean`, `graded` and `teeth`.
#' @noRd
graded_surface_index <- function(chart, field, implants = FALSE, third_molars = TRUE) {
  teeth <- fdi_teeth()
  if (!third_molars) {
    teeth <- teeth[!is_third_molar(teeth)]
  }
  grades <- numeric(0L)
  counted <- character(0L)
  for (tooth in teeth) {
    record <- chart$teeth[[tooth]]
    if (!is.list(record)) next
    selection <- json_scalar_chr(record[["toothSelection"]])
    is_implant <- !is.na(selection) && selection == "implant"
    if (is_implant != implants) next
    if (!implants && !is.na(selection) && !(tooth %in% present_teeth(chart, third_molars))) next

    values <- fhir_graded_map(record[[field]], .plaque_surfaces, 1, 3)
    if (length(values) == 0L) next
    grades <- c(grades, unname(values))
    counted <- c(counted, tooth)
  }
  if (length(grades) == 0L) {
    return(c(mean = NA_real_, graded = 0, teeth = 0))
  }
  c(mean = mean(grades), graded = as.numeric(length(grades)), teeth = as.numeric(length(counted)))
}

#' The Silness-Löe Plaque Index
#'
#' Plaque graded 0 to 3 by thickness at the gingival margin, rather than merely
#' recorded as present (Silness & Löe 1964). Four surfaces per tooth.
#'
#' @section What the mean is over:
#' The mean is over the surfaces that were GRADED. The chart stores a grade of 0
#' by not storing it, so a sound surface and an ungraded one look the same, and
#' averaging over every surface in the mouth would report an absence of plaque
#' wherever there is an absence of examination. The number of graded surfaces is
#' returned beside the mean so the denominator is never implicit.
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars are in scope.
#'
#' @return A named numeric vector: `mean`, `graded` and `teeth`. `mean` is `NA`
#'   when no surface is graded.
#'
#' @references
#' Silness J, Löe H (1964). Periodontal disease in pregnancy II: correlation
#' between oral hygiene and periodontal condition. *Acta Odontologica
#' Scandinavica* 22(1), 121-135. \doi{10.3109/00016356408993968}
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{"16":{"pi":{"mesial":2,"buccal":1}}}}'
#' )
#' plaque_index(chart)
#'
#' @seealso [plaque_control_record()] for the presence-only O'Leary record.
#' @export
plaque_index <- function(chart, third_molars = TRUE) {
  stop_if_not_chart(chart)
  graded_surface_index(chart, "pi", implants = FALSE, third_molars = third_molars)
}

#' The Löe-Silness Gingival Index
#'
#' Gingival inflammation graded 0 to 3 from colour, oedema and bleeding on
#' gentle probing (Löe & Silness 1963). Four surfaces per tooth.
#'
#' @inheritSection plaque_index What the mean is over
#'
#' @inheritParams plaque_index
#'
#' @return A named numeric vector: `mean`, `graded` and `teeth`. `mean` is `NA`
#'   when no surface is graded.
#'
#' @references
#' Löe H, Silness J (1963). Periodontal disease in pregnancy I: prevalence and
#' severity. *Acta Odontologica Scandinavica* 21(6), 533-551.
#' \doi{10.3109/00016356309011240}
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{"16":{"gi":{"mesial":2,"buccal":2}}}}'
#' )
#' gingival_index(chart)
#'
#' @export
gingival_index <- function(chart, third_molars = TRUE) {
  stop_if_not_chart(chart)
  graded_surface_index(chart, "gi", implants = FALSE, third_molars = third_molars)
}

#' The Mombelli peri-implant indices
#'
#' The modified Plaque Index and modified Sulcus Bleeding Index, graded 0 to 3
#' on four surfaces of an implant (Mombelli et al. 1987). They are the implant
#' counterparts of the Silness-Löe and Löe-Silness indices, and they apply to
#' implants only -- which is why they are here rather than folded into
#' [plaque_index()] and [gingival_index()].
#'
#' @inheritSection plaque_index What the mean is over
#'
#' @inheritParams plaque_index
#'
#' @return A list with `mpi` and `mbi`, each a named numeric vector of `mean`,
#'   `graded` and `teeth`, and `implants`, the number of implants in the mouth.
#'
#' @references
#' Mombelli A, van Oosten MAC, Schürch E, Lang NP (1987). The microbiota
#' associated with successful or failing osseointegrated titanium implants.
#' *Oral Microbiology and Immunology* 2(4), 145-151.
#' \doi{10.1111/j.1399-302X.1987.tb00298.x}
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"toothSelection":"implant","mpi":{"mesial":1},"mbi":{"mesial":2}}}}'
#' )
#' peri_implant_indices(chart)
#'
#' @export
peri_implant_indices <- function(chart, third_molars = TRUE) {
  stop_if_not_chart(chart)
  implants <- Filter(function(tooth) {
    record <- chart$teeth[[tooth]]
    is.list(record) && identical(json_scalar_chr(record[["toothSelection"]]), "implant")
  }, fdi_teeth())
  list(
    mpi = graded_surface_index(chart, "mpi", implants = TRUE, third_molars = third_molars),
    mbi = graded_surface_index(chart, "mbi", implants = TRUE, third_molars = third_molars),
    implants = length(implants)
  )
}

#' Furcation involvement
#'
#' Every graded furcation entrance in the mouth, on the Glickman scale of I to
#' IV (Glickman 1953), with the worst grade per tooth.
#'
#' Only a tooth with a furcation can have one: the molars, and the upper first
#' premolars. A tooth that has no entrance graded is absent from the result --
#' it is not a grade of 0, because 0 is not on Glickman's scale.
#'
#' @param chart An [odontogram_chart()].
#'
#' @return A data frame with one row per graded entrance: `tooth`, `entrance`
#'   and `grade`, with a `max_grade` attribute giving the worst in the mouth, or
#'   `NA` when nothing is graded.
#'
#' @references
#' Glickman I (1953). *Clinical Periodontology*. Philadelphia: WB Saunders.
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{"16":{"furcation":{"mesial":2,"buccal":1}}}}'
#' )
#' furcation_involvement(chart)
#'
#' @export
furcation_involvement <- function(chart) {
  stop_if_not_chart(chart)
  rows <- list()
  for (tooth in names(chart$teeth)) {
    record <- chart$teeth[[tooth]]
    if (!is.list(record)) next
    grades <- fhir_graded_map(record[["furcation"]], .furcation_entrances, 1, 4)
    for (entrance in names(grades)) {
      rows[[length(rows) + 1L]] <- data.frame(
        tooth = tooth, entrance = entrance, grade = unname(grades[[entrance]]),
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0L) {
    return(structure(
      data.frame(
        tooth = character(0L), entrance = character(0L), grade = numeric(0L),
        stringsAsFactors = FALSE
      ),
      max_grade = NA_real_
    ))
  }
  table <- do.call(rbind, rows)
  structure(table, max_grade = max(table$grade))
}

#' Gingival recession, classified
#'
#' Two classifications of the same recession, and they answer different
#' questions.
#'
#' The **Cairo RT type** is DERIVED here from the measurements (Cairo et al.
#' 2011): it turns on whether there is interproximal attachment loss and how it
#' compares with the buccal loss, because that is what predicts how much root
#' coverage is achievable. RT1 is recession with no interproximal attachment
#' loss, RT2 interproximal loss no greater than the buccal loss, and RT3
#' interproximal loss greater than the buccal loss.
#'
#' Attachment level here is the chart's own `CAL = PD + GM`, measured from the
#' CEJ, and RT1 is interproximal CAL below 1 mm -- the same threshold the
#' TypeScript engine applies, so the two implementations cannot disagree about a
#' tooth. Note what that convention means: an interproximal sulcus of 2 mm with
#' the margin AT the CEJ is 2 mm of attachment level and therefore RT2, not RT1.
#'
#' `cairo` is `NA` when the tooth has no approximal site charted. An unprobed
#' approximal site is not an approximal site with no attachment loss, and
#' reading it as one would hand every buccally-charted tooth the most favourable
#' type there is.
#'
#' The **Miller class** is AUTHORED by the clinician and read from the chart
#' (Miller 1985). It is not derived, because it turns on the position of the
#' mucogingival junction and on bone and soft-tissue loss in the interdental
#' area, which a probing record does not contain. Where the chart carries no
#' Miller class the column is `NA` -- that is a judgment nobody made, not a
#' class of none.
#'
#' @param chart An [odontogram_chart()].
#'
#' @return A data frame with one row per tooth with buccal recession: `tooth`,
#'   `recession_mm` (the buccal gingival margin, in mm apical to the CEJ),
#'   `cairo` and `miller`. Zero rows when no tooth has buccal recession.
#'
#' @references
#' Miller PD (1985). A classification of marginal tissue recession.
#' *International Journal of Periodontics and Restorative Dentistry* 5(2),
#' 8-13.
#'
#' Cairo F, Nieri M, Cincinelli S, Mervelt J, Pagliaro U (2011). The interproximal
#' clinical attachment level to classify gingival recessions and predict root
#' coverage outcomes: an explorative and reliability study. *Journal of Clinical
#' Periodontology* 38(7), 661-666. \doi{10.1111/j.1600-051X.2011.01732.x}
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "13":{"perio":{"pd":{"B":2,"MB":2,"DB":2},"gm":{"B":3}},"millerClass":"i"}}}'
#' )
#' recession_classes(chart)
#'
#' # Without an approximal site there is no Cairo type to give.
#' recession_classes(read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "13":{"perio":{"pd":{"B":2},"gm":{"B":3}}}}}'
#' ))
#'
#' @export
recession_classes <- function(chart) {
  stop_if_not_chart(chart)
  sites <- perio_sites_table(chart)
  rows <- list()

  for (tooth in unique(sites$tooth)) {
    tooth_sites <- sites[sites$tooth == tooth, , drop = FALSE]
    buccal <- tooth_sites[tooth_sites$site == "B", , drop = FALSE]
    # Cairo's classification is of a buccal recession, so a tooth whose buccal
    # margin is at or coronal to the CEJ has no recession to classify.
    if (nrow(buccal) == 0L || buccal$gm[[1L]] <= 0) next

    buccal_cal <- buccal$cal[[1L]]
    approximal <- tooth_sites[tooth_sites$site %in% c("MB", "DB"), , drop = FALSE]

    # An unprobed approximal site is not an approximal site with no attachment
    # loss. Treating it as zero would classify every tooth charted buccally only
    # as RT1 -- the most favourable type there is, and a prognosis nobody made.
    cairo <- if (nrow(approximal) == 0L) {
      NA_character_
    } else if (max(approximal$cal) < 1) {
      "RT1"
    } else if (max(approximal$cal) <= buccal_cal) {
      "RT2"
    } else {
      "RT3"
    }

    miller <- json_scalar_chr(chart$teeth[[tooth]][["millerClass"]])
    if (!is.na(miller) && identical(miller, "none")) miller <- NA_character_

    rows[[length(rows) + 1L]] <- data.frame(
      tooth = tooth, recession_mm = buccal$gm[[1L]],
      cairo = cairo, miller = miller, stringsAsFactors = FALSE
    )
  }

  if (length(rows) == 0L) {
    return(data.frame(
      tooth = character(0L), recession_mm = numeric(0L),
      cairo = character(0L), miller = character(0L), stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, rows)
}

#' Peri-implant health and disease
#'
#' The peri-implant status of every implant in the mouth, as the chart records
#' it, with the measurements that bear on it.
#'
#' @section Why the status is read and not derived:
#' The 2018 World Workshop defines peri-implantitis by bleeding or suppuration
#' on probing TOGETHER WITH an increase in probing depth and radiographic bone
#' loss beyond initial remodelling (Berglundh et al. 2018). Two of those three
#' are changes over time against a baseline, and no single chart holds a
#' baseline. The status here is therefore the clinician's recorded judgment, and
#' the bleeding and probing measurements beside it are the evidence a reader can
#' check it against -- not a derivation of it.
#'
#' @param chart An [odontogram_chart()].
#'
#' @return A data frame with one row per implant: `tooth`, `status` as recorded
#'   (`NA` where none is), `max_pd`, `bop_percent` over that implant's charted
#'   sites, and `mbi_mean`. Zero rows when the mouth has no implant.
#'
#' @references
#' Berglundh T, Armitage G, Araujo MG, et al. (2018). Peri-implant diseases and
#' conditions: consensus report of workgroup 4 of the 2017 World Workshop on the
#' Classification of Periodontal and Peri-Implant Diseases and Conditions.
#' *Journal of Clinical Periodontology* 45(S20), S286-S291.
#' \doi{10.1111/jcpe.12957}
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "16":{"toothSelection":"implant","periImplant":"mucositis",
#'            "perio":{"pd":{"MB":4,"B":3},"bop":["MB"]},"mbi":{"mesial":2}}}}'
#' )
#' peri_implant_status(chart)
#'
#' @seealso [peri_implant_indices()] for the whole-mouth Mombelli means.
#' @export
peri_implant_status <- function(chart) {
  stop_if_not_chart(chart)
  rows <- list()
  for (tooth in names(chart$teeth)) {
    record <- chart$teeth[[tooth]]
    if (!is.list(record)) next
    if (!identical(json_scalar_chr(record[["toothSelection"]]), "implant")) next

    perio <- record[["perio"]]
    pd <- if (is.list(perio)) perio[["pd"]] else NULL
    bleeding <- unlist(if (is.list(perio)) perio[["bop"]] else NULL, use.names = FALSE)
    bleeding <- bleeding[is.character(bleeding)]
    sites <- unlist(perio_spec()[["reduction"]][["sites"]], use.names = FALSE)
    depths <- vapply(sites, function(s) {
      json_scalar_num(if (is.list(pd)) pd[[s]] else NULL)
    }, numeric(1L))
    charted <- sites[is.finite(depths)]

    mbi <- fhir_graded_map(record[["mbi"]], .plaque_surfaces, 1, 3)
    status <- json_scalar_chr(record[["periImplant"]])
    if (!is.na(status) && identical(status, "none")) status <- NA_character_

    rows[[length(rows) + 1L]] <- data.frame(
      tooth = tooth,
      status = status,
      max_pd = if (length(charted) == 0L) NA_real_ else max(depths[is.finite(depths)]),
      bop_percent = if (length(charted) == 0L) {
        NA_real_
      } else {
        length(intersect(charted, bleeding)) / length(charted) * 100
      },
      mbi_mean = if (length(mbi) == 0L) NA_real_ else mean(mbi),
      stringsAsFactors = FALSE
    )
  }
  if (length(rows) == 0L) {
    return(data.frame(
      tooth = character(0L), status = character(0L), max_pd = numeric(0L),
      bop_percent = numeric(0L), mbi_mean = numeric(0L), stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, rows)
}
