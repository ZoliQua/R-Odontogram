# The 2017 classification, held to both halves of the published vectors.
#
# The reduction and the derivation are tested separately because they fail
# separately: an implementation can be exactly right about every threshold and
# still stage the wrong mouth. Fifteen reduction vectors and forty-five
# derivation vectors say which of the two is wrong when one of them is.

perio_vectors <- function() spec_json("perio-classification-vectors.json")

test_that("every published reduction vector reproduces, case by case", {
  cases <- perio_vectors()$reduction$cases
  expect_gte(length(cases), 15L)
  for (case in cases) {
    expect_equal(
      perio_reduce(case$payload$teeth, case$payload$case),
      case$expected,
      info = json_scalar_chr(case$id)
    )
  }
})

test_that("every published derivation vector reproduces, case by case", {
  cases <- perio_vectors()$cases
  expect_gte(length(cases), 45L)
  for (case in cases) {
    got <- perio_derive(case$input)
    expect_equal(got, case$expected, info = json_scalar_chr(case$id))
  }
})

test_that("the four output vocabularies are the specification's, in full", {
  axes <- perio_vectors()$axes
  seen <- list(diagnosis = character(), stage = character(), grade = character(), extent = character())
  for (case in perio_vectors()$cases) {
    for (axis in names(seen)) {
      seen[[axis]] <- c(seen[[axis]], json_scalar_chr(case$expected[[axis]]))
    }
  }
  for (axis in names(seen)) {
    published <- unlist(axes[[axis]], use.names = FALSE)
    expect_setequal(unique(seen[[axis]]), published)
  }
})

test_that("every reduction case reduces to all 32 positions, in the published order", {
  order <- as.numeric(unlist(perio_vectors()$reduction$teethInOrder, use.names = FALSE))
  expect_length(order, 32L)
  for (case in perio_vectors()$reduction$cases) {
    got <- perio_reduce(case$payload$teeth, case$payload$case)
    expect_equal(vapply(got$teeth, function(t) t$toothNo, numeric(1L)), order,
      info = json_scalar_chr(case$id)
    )
  }
})

test_that("the two site groups partition the six probing sites", {
  reduction <- perio_vectors()$reduction
  sites <- unlist(reduction$sites, use.names = FALSE)
  interdental <- unlist(reduction$interdentalSites, use.names = FALSE)
  buccal_oral <- unlist(reduction$buccalOralSites, use.names = FALSE)
  expect_setequal(c(interdental, buccal_oral), sites)
  expect_length(intersect(interdental, buccal_oral), 0L)
})

# ---- The decisions a threshold table alone would not pin ------------------

chart_of <- function(teeth, case = NULL) {
  payload <- list(version = "2.22", globals = list(), teeth = teeth)
  if (!is.null(case)) payload$case <- case
  suppressWarnings(odontogram_chart(payload, validate = "none"))
}

probed <- function(pd, gm = NULL, bop = NULL) {
  perio <- list(pd = pd)
  if (!is.null(gm)) perio$gm <- gm
  if (!is.null(bop)) perio$bop <- bop
  list(perio = perio)
}

test_that("attachment loss confined to neighbours is not a periodontitis case", {
  # Two affected teeth are not enough: they have to be non-adjacent. Loss on a
  # pair of neighbours is more consistent with a local defect, and 16/17 are
  # consecutive positions in the same arch.
  adjacent <- chart_of(list(
    `16` = probed(list(MB = 4)), `17` = probed(list(MB = 4))
  ))
  expect_identical(perio_classification(adjacent)$diagnosis, "health")

  apart <- chart_of(list(
    `16` = probed(list(MB = 4)), `26` = probed(list(MB = 4))
  ))
  expect_identical(perio_classification(apart)$diagnosis, "periodontitis")
})

test_that("the midline pair is adjacent and the arch boundary is not", {
  # 11/21 are consecutive within the upper arch, so they are neighbours across
  # the midline. 28 and 48 are consecutive in the published tooth order but sit
  # in DIFFERENT arches, so they are not neighbours at all -- the one place
  # where reading adjacency off that single list would be wrong.
  expect_true(perio_adjacent(11, 21))
  expect_true(perio_adjacent(41, 31))
  expect_false(perio_adjacent(28, 48))

  midline <- chart_of(list(`11` = probed(list(MB = 4)), `21` = probed(list(MB = 4))))
  expect_identical(perio_classification(midline)$diagnosis, "health")

  boundary <- chart_of(list(`28` = probed(list(MB = 4)), `48` = probed(list(MB = 4))))
  expect_identical(perio_classification(boundary)$diagnosis, "periodontitis")
})

test_that("a buccal pocket is not reported as interdental attachment loss", {
  # The reason the reduction keeps two maxima. One maximum over all six sites
  # would read these two buccal pockets as interdental loss at non-adjacent
  # teeth and diagnose periodontitis from a pattern that does not qualify under
  # the primary criterion.
  buccal_only <- chart_of(list(
    `16` = probed(list(B = 3)), `26` = probed(list(B = 3))
  ))
  expect_identical(perio_classification(buccal_only)$diagnosis, "health")
  # A single maximum over all six sites WOULD have reported 3 mm of interdental
  # loss at two non-adjacent teeth here, which is the primary criterion met.
  reduced <- perio_reduce(buccal_only$teeth, NULL)
  tooth <- Filter(function(t) t$toothNo == 16, reduced$teeth)[[1L]]
  expect_equal(tooth$buccalOralCal, 3)
  expect_equal(tooth$interdentalCal, 0)

  # The buccal/oral FALLBACK does qualify a case, but it needs both halves: 3 mm
  # of buccal CAL AND a pocket deeper than 3 mm, at two teeth. The 3 mm pocket
  # above fails the second half by exactly one millimetre.
  fallback <- chart_of(list(
    `16` = probed(list(B = 4), gm = list(B = 1)),
    `26` = probed(list(B = 4), gm = list(B = 1))
  ))
  expect_identical(perio_classification(fallback)$diagnosis, "periodontitis")
})

test_that("an extraction socket counts as present and a gap does not", {
  # Presence is the extent denominator, so this decides localized vs generalized
  # as much as it decides what is measurable.
  reduce_of <- function(selection) {
    teeth <- stats::setNames(list(list(toothSelection = selection)), "16")
    got <- perio_reduce(teeth, NULL)
    Filter(function(t) t$toothNo == 16, got$teeth)[[1L]]$present
  }
  expect_true(reduce_of("no-tooth-after-extraction"))
  expect_true(reduce_of("tooth-under-gum"))
  expect_false(reduce_of("none"))
  expect_false(reduce_of("implant"))
})

test_that("bleeding on a site nobody probed counts in neither half of %BOP", {
  # A mark on an unprobed site is not evidence, and letting it into the
  # denominator would quietly dilute the score of a real examination.
  charted <- chart_of(list(`16` = probed(list(MB = 3, B = 3), bop = list("MB"))))
  expect_equal(perio_reduce(charted$teeth, NULL)$bopPercent, 50)

  uncharted <- chart_of(list(`16` = probed(list(MB = 3, B = 3), bop = list("MB", "DL"))))
  expect_equal(perio_reduce(uncharted$teeth, NULL)$bopPercent, 50)
})

test_that("%BOP is one whole-mouth number to one decimal, rounded half up", {
  # 1 of 3 sites is 33.333…%, which the engine publishes as 33.3; and the
  # rounding is JavaScript's, which rounds a half UP where R rounds it to even.
  chart <- chart_of(list(`16` = probed(list(MB = 3, B = 3, DB = 3), bop = list("MB"))))
  expect_equal(perio_reduce(chart$teeth, NULL)$bopPercent, 33.3)
  expect_equal(round_half_up(123.5), 124)
  expect_equal(round_half_up(124.5), 125)
})

test_that("bleeding alone is gingivitis, and 10% is the threshold", {
  # Every site is charted with a margin 3 mm CORONAL to the CEJ, so the pocket
  # is a pseudopocket and the attachment loss is nil -- swollen gums over an
  # intact attachment, which is the gingivitis picture. Without that the depths
  # alone would be attachment loss and the case would be periodontitis.
  bop_at <- function(bleeding, total) {
    sites <- c("MB", "B", "DB", "ML", "L", "DL")
    teeth <- list()
    remaining_bleed <- bleeding
    remaining <- total
    for (tooth in c("16", "26", "36", "46", "17", "27")) {
      if (remaining <= 0L) break
      take <- min(remaining, 6L)
      used <- sites[seq_len(take)]
      bleed <- min(remaining_bleed, take)
      teeth[[tooth]] <- probed(
        stats::setNames(as.list(rep(3, take)), used),
        gm = stats::setNames(as.list(rep(-3, take)), used),
        bop = as.list(used[seq_len(bleed)])
      )
      remaining_bleed <- remaining_bleed - bleed
      remaining <- remaining - take
    }
    perio_classification(chart_of(teeth))$diagnosis
  }
  expect_identical(bop_at(3L, 30L), "gingivitis")
  expect_identical(bop_at(2L, 30L), "health")
})

test_that("tooth loss to periodontitis raises the stage on its own", {
  # The PR #41 case the specification cites: 1-4 teeth lost is a stage III
  # criterion in its own right, so it raises a case that CAL alone would stage
  # at I or II. An independent reimplementation carried this bug once.
  teeth <- list(`16` = probed(list(MB = 2)), `26` = probed(list(MB = 2)))
  mild <- perio_classification(chart_of(teeth))
  expect_identical(mild$diagnosis, "periodontitis")
  expect_identical(mild$stage, "I")

  raised <- perio_classification(chart_of(teeth, case = list(toothLossPerio = 2)))
  expect_identical(raised$stage, "III")

  stage_four <- perio_classification(chart_of(teeth, case = list(toothLossPerio = 5)))
  expect_identical(stage_four$stage, "IV")
})

test_that("complexity raises a stage and never lowers one", {
  severe <- list(`16` = probed(list(MB = 7)), `26` = probed(list(MB = 7)))
  expect_identical(perio_classification(chart_of(severe))$stage, "III")

  shallow <- list(`16` = probed(list(MB = 2)), `26` = probed(list(MB = 2)))
  expect_identical(perio_classification(chart_of(shallow))$stage, "I")

  deep_pocket <- list(
    `16` = probed(list(MB = 2, B = 6)), `26` = probed(list(MB = 2))
  )
  expect_identical(perio_classification(chart_of(deep_pocket))$stage, "III")

  furcated <- shallow
  furcated$`16`$furcation <- list(mesial = 2)
  expect_identical(perio_classification(chart_of(furcated))$stage, "III")
})

test_that("the molar-incisor pattern is checked before the percentage split", {
  # The pattern is not gated by the 30% threshold in EITHER direction: these six
  # teeth are 19% of a full dentition, which the percentage split would call
  # localized, and it is still the molar-incisor pattern -- precisely because
  # the canines and premolars are spared.
  affected <- c("16", "26", "36", "46", "11", "21")
  teeth <- stats::setNames(lapply(affected, function(x) probed(list(MB = 4))), affected)
  expect_identical(perio_classification(chart_of(teeth))$extent, "molar-incisor")

  # One affected premolar and the pattern is gone; what is left is the
  # percentage split.
  teeth$`24` <- probed(list(MB = 4))
  expect_identical(perio_classification(chart_of(teeth))$extent, "localized")
})

test_that("the extent denominator is every present tooth, not every charted one", {
  # A chart records the teeth that were examined; the denominator is the mouth.
  # Eleven affected teeth out of the 32 positions a full dentition has is 34%,
  # and the same eleven would be 100% of the teeth charted here.
  affected <- c("16", "15", "14", "26", "25", "24", "36", "35", "46", "45", "44")
  teeth <- stats::setNames(lapply(affected, function(x) probed(list(MB = 4))), affected)
  expect_identical(perio_classification(chart_of(teeth))$extent, "generalized")

  # Pull three of them and the proportion falls under 30% -- the affected count
  # has not changed, only how much mouth there is to compare it against.
  teeth[["18"]] <- list(toothSelection = "none")
  fewer <- teeth[setdiff(names(teeth), c("44", "45", "46"))]
  expect_identical(perio_classification(chart_of(fewer))$extent, "localized")
})

test_that("stage and extent read na off a periodontitis case, but grade does not", {
  # Stage and extent describe a periodontitis case. The grade describes the
  # patient's rate of progression and risk, so it is reported whatever the
  # diagnosis -- here escalated by smoking on a mouth with no attachment loss.
  healthy <- perio_classification(chart_of(list(), case = list(
    smokingStatus = "current", cigarettesPerDay = 20
  )))
  expect_identical(healthy$diagnosis, "health")
  expect_identical(healthy$stage, "na")
  expect_identical(healthy$extent, "na")
  expect_identical(healthy$grade, "C")
})

test_that("a known 'never smoked' is a fact, and an unknown is not", {
  # Both read as bucket A, but they differ in whether the grade can be derived
  # at all: with nothing known, the grade is indeterminate rather than assumed.
  unknown <- perio_classification(chart_of(list()))
  expect_identical(unknown$grade, "indeterminate")
  expect_identical(unknown$buckets$smoking, "A")
  expect_null(unknown$buckets$direct)

  known <- perio_classification(chart_of(list(), case = list(smokingStatus = "never")))
  expect_identical(known$grade, "B")
})

test_that("the bone-loss-to-age ratio grades, and age zero is not a divisor", {
  grade_of <- function(case) perio_classification(chart_of(list(), case = case))$grade
  expect_identical(grade_of(list(age = 50, maxRblPercent = 10)), "A")
  expect_identical(grade_of(list(age = 50, maxRblPercent = 20)), "B")
  expect_identical(grade_of(list(age = 50, maxRblPercent = 60)), "C")
  # Age 0 would divide by zero; it is treated as no direct evidence, and with
  # both modifiers unknown there is nothing else to grade on.
  expect_identical(grade_of(list(age = 0, maxRblPercent = 60)), "indeterminate")
})

test_that("an override replaces one axis and says that it did", {
  teeth <- list(`16` = probed(list(MB = 7)), `26` = probed(list(MB = 7)))
  pinned <- perio_classification(chart_of(teeth, case = list(
    stageOverride = "IV", extentOverride = "molar-incisor"
  )))
  expect_identical(pinned$stage, "IV")
  expect_identical(pinned$extent, "molar-incisor")
  expect_identical(pinned$derived$stage, "III")
  expect_identical(unname(pinned$overridden[c("stage", "extent")]), c(TRUE, TRUE))
  expect_false(pinned$overridden[["diagnosis"]])
})

test_that("an override outside its axis's values is ignored, not applied", {
  # The derivation's two placeholders are deliberately not overridable: an
  # override names a concrete clinical value. A foreign string is a producer
  # defect, and the derived value is the safer thing to report.
  teeth <- list(`16` = probed(list(MB = 7)), `26` = probed(list(MB = 7)))
  for (value in list("na", "indeterminate", "stage-5", 3)) {
    got <- perio_classification(chart_of(teeth, case = list(stageOverride = value)))
    expect_identical(got$stage, "III")
    expect_false(got$overridden[["stage"]])
  }
})

test_that("a foreign status enum reads as unknown rather than being passed through", {
  meta <- perio_meta(list(smokingStatus = "vaping", diabetesStatus = "maybe"))
  expect_identical(meta$smokingStatus, "unknown")
  expect_identical(meta$diabetesStatus, "unknown")
})

test_that("an unknown site key and a non-FDI tooth key are ignored", {
  chart <- chart_of(list(`16` = probed(list(MB = 3, XX = 9))))
  reduced <- perio_reduce(chart$teeth, NULL)
  tooth <- Filter(function(t) t$toothNo == 16, reduced$teeth)[[1L]]
  expect_equal(tooth$maxPd, 3)

  # A non-FDI key never reaches the reduction: the chart drops it on read and
  # records that it did.
  stray <- suppressWarnings(odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`50` = probed(list(MB = 9)))
  ), validate = "none"))
  expect_identical(chart_dropped(stray), "50")
  expect_equal(max(vapply(perio_reduce(stray$teeth, NULL)$teeth, function(t) t$maxPd, numeric(1L))), 0)
})
