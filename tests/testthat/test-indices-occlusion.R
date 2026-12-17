# Occlusal function and partial edentulism.
#
# These read nothing but which teeth are there, so every test here is a mouth
# built to one purpose with its answer worked out by hand. The thing being
# guarded is that the four indices DISAGREE where their definitions disagree:
# a fixed bridge supports an Eichner zone, is not a functional-dentition tooth,
# and leaves a Kennedy edentulous area exactly where it stands.

chart_of <- function(teeth) {
  suppressWarnings(odontogram_chart(
    list(version = "2.22", globals = list(), teeth = teeth),
    validate = "none"
  ))
}

gone <- function(...) {
  teeth <- c(...)
  stats::setNames(lapply(teeth, function(...) list(toothSelection = "none")), teeth)
}

# The in-scope positions of each arch, third molars excluded as the defaults do.
.upper_in_scope <- function() {
  c("17", "16", "15", "14", "13", "12", "11", "21", "22", "23", "24", "25", "26", "27")
}
.lower_in_scope <- function() {
  c("47", "46", "45", "44", "43", "42", "41", "31", "32", "33", "34", "35", "36", "37")
}

test_that("a complete dentition is A1 with four zones and twelve occlusal units", {
  full <- chart_of(list())
  eichner <- eichner_index(full)
  expect_identical(eichner$class, "A1")
  expect_identical(eichner$zones, 4L)

  # The published maximum, and the reason the weighting is not optional: four
  # premolar pairs at one unit and four molar pairs at two make twelve, where an
  # unweighted count of occluding pairs would say eight.
  units <- occlusal_units(full)
  expect_identical(unname(units[["units"]]), 12)
  expect_identical(unname(units[["premolar_pairs"]]), 4)
  expect_identical(unname(units[["molar_pairs"]]), 4)
  expect_identical(unname(units[["maximum"]]), 12)
})

test_that("a molar pair is worth two units and a premolar pair one", {
  # One molar pair left, nothing else posterior.
  molar_only <- chart_of(gone(
    "14", "15", "17", "24", "25", "26", "27",
    "44", "45", "47", "34", "35", "36", "37"
  ))
  expect_identical(unname(occlusal_units(molar_only)[["units"]]), 2)
  expect_identical(unname(occlusal_units(molar_only)[["molar_pairs"]]), 1)

  # One premolar pair left, nothing else.
  premolar_only <- chart_of(gone(
    "15", "16", "17", "24", "25", "26", "27",
    "45", "46", "47", "34", "35", "36", "37"
  ))
  expect_identical(unname(occlusal_units(premolar_only)[["units"]]), 1)
  expect_identical(unname(occlusal_units(premolar_only)[["premolar_pairs"]]), 1)
})

test_that("group A's classes are about where teeth were lost, not where support is", {
  # All four zones still supported, because a zone needs only one tooth each
  # side -- but teeth have been lost, so this is not A1.
  upper_only <- chart_of(gone("14", "16", "24", "26"))
  expect_identical(eichner_index(upper_only)$zones, 4L)
  expect_identical(eichner_index(upper_only)$class, "A2")

  both_arches <- chart_of(gone("14", "16", "24", "26", "44", "46"))
  expect_identical(eichner_index(both_arches)$zones, 4L)
  expect_identical(eichner_index(both_arches)$class, "A3")
})

test_that("group B counts down from three zones and B4 is the anterior bite", {
  # Drop one zone at a time by clearing a whole region in one arch.
  b1 <- chart_of(gone("16", "17"))
  expect_identical(eichner_index(b1)$class, "B1")
  expect_identical(eichner_index(b1)$zones, 3L)

  b2 <- chart_of(gone("16", "17", "26", "27"))
  expect_identical(eichner_index(b2)$class, "B2")

  b3 <- chart_of(gone("16", "17", "26", "27", "14", "15"))
  expect_identical(eichner_index(b3)$class, "B3")

  # No posterior support at all, but the front teeth still meet.
  b4 <- chart_of(gone(
    "14", "15", "16", "17", "24", "25", "26", "27"
  ))
  expect_identical(eichner_index(b4)$class, "B4")
  expect_identical(eichner_index(b4)$zones, 0L)
  expect_true(eichner_index(b4)$anterior_contact)
})

test_that("group C is no contact at all, and its three classes are about teeth remaining", {
  # Upper teeth and lower teeth, but none of them opposing.
  upper_front_lower_back <- chart_of(c(
    gone("14", "15", "16", "17", "24", "25", "26", "27"),
    gone("41", "42", "43", "31", "32", "33")
  ))
  c1 <- eichner_index(upper_front_lower_back)
  expect_identical(c1$zones, 0L)
  expect_false(c1$anterior_contact)
  expect_identical(c1$class, "C1")

  lower_gone <- chart_of(gone(.lower_in_scope()))
  expect_identical(eichner_index(lower_gone)$class, "C2")

  nothing <- chart_of(gone(c(.lower_in_scope(), .upper_in_scope())))
  expect_identical(eichner_index(nothing)$class, "C3")
})

test_that("a fixed prosthesis supports a zone and a removable one does not", {
  # 17 is gone, so the whole right molar zone hangs on what 16 is -- and
  # nothing else in the mouth changes between these four charts.
  at_16 <- function(record) {
    chart_of(c(gone("17"), stats::setNames(list(record), "16")))
  }

  # A bridge pontic is a fixed prosthesis and holds the zone.
  bridge <- at_16(list(toothSelection = "none", restorationType = "bridge"))
  expect_identical(eichner_index(bridge)$zones, 4L)
  expect_identical(eichner_index(bridge, prostheses = FALSE)$zones, 3L)

  # A bare implant is not loaded and meets no antagonist.
  expect_identical(eichner_index(at_16(list(toothSelection = "implant")))$zones, 3L)

  # The same implant, now carrying a crown.
  crowned <- at_16(list(toothSelection = "implant", restorationType = "crown"))
  expect_identical(eichner_index(crowned)$zones, 4L)

  # An overdenture attachment is removable, and Eichner's definition says fixed.
  denture <- at_16(list(toothSelection = "implant", prosthesis = "locator-denture"))
  expect_identical(eichner_index(denture)$zones, 3L)
})

test_that("the functional-dentition criterion counts natural teeth and nothing else", {
  # Exactly twenty natural teeth: the criterion's own boundary.
  twenty <- chart_of(gone("18", "17", "16", "28", "27", "26", "48", "47", "38", "37", "36", "35"))
  counts <- functional_dentition(twenty)
  expect_identical(unname(counts[["teeth"]]), 20)
  expect_identical(unname(counts[["functional"]]), 1)

  nineteen <- chart_of(gone(
    "18", "17", "16", "28", "27", "26", "48", "47", "38", "37", "36", "35", "34"
  ))
  expect_identical(unname(functional_dentition(nineteen)[["teeth"]]), 19)
  expect_identical(unname(functional_dentition(nineteen)[["functional"]]), 0)

  # Twenty teeth in the arch, two of them implant crowns. They restore the
  # function and do NOT restore the criterion, which reads "at least twenty
  # natural teeth, WITHOUT prosthesis" -- the substance of it, not an oversight.
  restored <- chart_of(c(
    gone("18", "17", "16", "28", "27", "26", "48", "47", "38", "37", "34", "44"),
    list(
      `36` = list(toothSelection = "implant", restorationType = "crown"),
      `35` = list(toothSelection = "implant", restorationType = "crown")
    )
  ))
  restored_counts <- functional_dentition(restored)
  expect_identical(unname(restored_counts[["teeth"]]), 18)
  expect_identical(unname(restored_counts[["functional"]]), 0)
  expect_identical(unname(restored_counts[["prosthetic"]]), 2)

  # The same two crowns DO count as occlusal support, which is the disagreement
  # between the definitions stated as an assertion rather than as prose.
  expect_gt(
    unname(occlusal_units(restored, prostheses = TRUE)[["units"]]),
    unname(occlusal_units(restored, prostheses = FALSE)[["units"]])
  )
})

test_that("an unerupted tooth is counted apart from both present and absent", {
  under_gum <- chart_of(list(`38` = list(toothSelection = "tooth-under-gum")))
  counts <- functional_dentition(under_gum)
  expect_identical(unname(counts[["teeth"]]), 31)
  expect_identical(unname(counts[["unerupted"]]), 1)
  # It meets no antagonist, so it supports nothing.
  expect_identical(unname(occlusal_units(under_gum, third_molars = TRUE)[["units"]]), 14)
})

test_that("Kennedy classes follow the most posterior area", {
  # Bilateral free end.
  class_i <- kennedy_classification(chart_of(gone("16", "17", "26", "27")))$upper
  expect_identical(class_i$class, "I")
  expect_identical(class_i$modifications, 0L)

  # Unilateral free end.
  class_ii <- kennedy_classification(chart_of(gone("16", "17")))$upper
  expect_identical(class_ii$class, "II")
  expect_identical(class_ii$modifications, 0L)

  # Bounded on both sides.
  class_iii <- kennedy_classification(chart_of(gone("15", "16")))$upper
  expect_identical(class_iii$class, "III")
  expect_identical(class_iii$modifications, 0L)

  # A single area crossing the midline, in front of every remaining tooth.
  class_iv <- kennedy_classification(chart_of(gone("12", "11", "21", "22")))$upper
  expect_identical(class_iv$class, "IV")
  expect_identical(class_iv$modifications, 0L)
})

test_that("areas other than the determining one are modifications, counted not measured", {
  # Rule 7: a one-tooth gap and a four-tooth gap are both one modification.
  small <- kennedy_classification(chart_of(gone("16", "17", "26", "27", "12")))$upper
  large <- kennedy_classification(chart_of(gone("16", "17", "26", "27", "12", "11", "21", "22")))$upper
  expect_identical(small$class, "I")
  expect_identical(small$modifications, 1L)
  expect_identical(large$class, "I")
  expect_identical(large$modifications, 1L)

  two <- kennedy_classification(chart_of(gone("16", "17", "26", "27", "12", "24")))$upper
  expect_identical(two$modifications, 2L)
})

test_that("rule 8 keeps a midline area from being Class IV when it is not alone", {
  # The same anterior area, but now with a posterior gap as well. Rule 5 hands
  # the class to the posterior area and rule 8 forbids a Class IV modification,
  # so this is III mod 1 and not IV mod 1.
  arch <- kennedy_classification(chart_of(gone("12", "11", "21", "22", "25")))$upper
  expect_identical(arch$class, "III")
  expect_identical(arch$modifications, 1L)
})

test_that("a prosthesis does not move a Kennedy area, unlike an Eichner zone", {
  # The bridge restores the bite; the arch is still a Class II arch, because
  # Kennedy classifies where the teeth are gone.
  bridged <- chart_of(c(
    gone("17"),
    list(`16` = list(toothSelection = "none", restorationType = "bridge"))
  ))
  arch <- kennedy_classification(bridged)$upper
  expect_identical(arch$class, "II")
  expect_identical(unlist(arch$areas, use.names = FALSE), c("17", "16"))
  expect_identical(eichner_index(bridged)$zones, 4L)
})

test_that("an arch with nothing to classify says so instead of guessing", {
  complete <- kennedy_classification(chart_of(list()))$upper
  expect_true(is.na(complete$class))
  expect_match(complete$note, "complete arch")

  empty <- kennedy_classification(chart_of(gone(.upper_in_scope())))$upper
  expect_true(is.na(empty$class))
  expect_match(empty$note, "partially edentulous")

  # The other arch is classified independently of this one.
  expect_identical(kennedy_classification(chart_of(gone(.upper_in_scope())))$lower$note,
    "complete arch: no edentulous area to classify")
})

test_that("third molars are out of scope by default and can be put back", {
  thirds <- chart_of(gone("18", "28", "38", "48"))
  # Applegate's rule 2: a missing third molar nobody will replace is not an area.
  expect_true(is.na(kennedy_classification(thirds)$upper$class))
  expect_identical(kennedy_classification(thirds, third_molars = TRUE)$upper$class, "I")
  expect_identical(eichner_index(thirds)$class, "A1")
  expect_identical(eichner_index(thirds, third_molars = TRUE)$class, "A3")
})

test_that("a flag that is not a flag is refused", {
  full <- chart_of(list())
  expect_error(eichner_index(full, prostheses = "yes"), "must be TRUE or FALSE")
  expect_error(occlusal_units(full, third_molars = NA), "must be TRUE or FALSE")
  expect_error(functional_dentition(full, third_molars = c(TRUE, FALSE)), "must be TRUE or FALSE")
  expect_error(kennedy_classification(full, third_molars = 1), "must be TRUE or FALSE")
  expect_error(eichner_index("not a chart"), "expected an `odontogram_chart`")
})
