# The caries indices.
#
# Where a source publication gives a worked figure, that figure is the test.
# Where it does not, the test states the DEFINITION's edge: which tooth counts
# once, which denominator is which, and what happens when there is nothing to
# count -- the three places an index implementation goes quietly wrong.

chart_of <- function(teeth, ...) {
  payload <- utils::modifyList(
    list(version = "2.22", globals = list(), teeth = teeth), list(...)
  )
  suppressWarnings(odontogram_chart(payload, validate = "none"))
}

test_that("a sound mouth has a DMFT of zero and an empty one has none at all", {
  # The distinction this package exists to keep. A chart that records 32 sound
  # teeth says "caries-free"; a mouth with nothing assessable has said nothing,
  # and reporting 0 for it would put a clinical claim in the data.
  expect_identical(unname(dmft(chart_of(list()))[["DMFT"]]), 0)

  gone <- stats::setNames(
    rep(list(list(toothSelection = "none")), 32L), fdi_teeth()
  )
  excluded <- dmft(chart_of(gone), missing = "exclude")
  expect_true(is.na(excluded[["DMFT"]]))
  expect_identical(unname(excluded[["n_teeth"]]), 0)

  # Under the default policy the same mouth is a complete caries experience,
  # which is the right answer to a different question.
  expect_identical(unname(dmft(chart_of(gone))[["DMFT"]]), 32)
})

test_that("a tooth is counted once, and decay outranks a filling", {
  # Recurrent caries is caries. A tooth with both must not be counted twice, and
  # must not be reported as successfully treated.
  both <- chart_of(list(`16` = list(
    caries = list("caries-occlusal"),
    fillingSurfaces = list("occlusal"), fillingMaterial = "composite",
    fillingSurfaceMaterials = list(occlusal = "composite")
  )))
  counts <- dmft(both)
  expect_identical(unname(counts[c("D", "F", "DMFT")]), c(1, 0, 1))
})

test_that("an implant is not a tooth under either missing policy", {
  # It is not a tooth, and the tooth it replaced is already counted by its own
  # absence -- counting the implant too would count one loss twice.
  chart <- chart_of(list(`16` = list(toothSelection = "implant")))
  expect_identical(unname(dmft(chart)[["DMFT"]]), 0)
  expect_identical(unname(dmft(chart)[["n_teeth"]]), 31)
  expect_identical(unname(dmft(chart, missing = "exclude")[["n_teeth"]]), 31)
})

test_that("an unerupted tooth is dropped, not scored sound", {
  # It has no surface exposed to decay. Scoring it sound would let a mouth with
  # four impacted third molars look healthier than one without them.
  chart <- chart_of(list(`18` = list(toothSelection = "tooth-under-gum")))
  expect_identical(unname(dmft(chart)[["n_teeth"]]), 31)
  expect_identical(unname(dmft(chart)[["DMFT"]]), 0)
  expect_identical(unname(dmfs(chart)[["n_surfaces"]]), 148 - 5)
})

test_that("third molars can be left out, making the dentition 28 teeth", {
  expect_identical(unname(dmft(chart_of(list()))[["n_teeth"]]), 32)
  expect_identical(unname(dmft(chart_of(list()), third_molars = FALSE)[["n_teeth"]]), 28)
})

test_that("a full dentition has 128 surfaces, not 140", {
  # Four surfaces on an anterior tooth and five on a posterior one: the WHO
  # count does not include an anterior tooth's incisal edge. Twelve anteriors
  # and sixteen posteriors is 48 + 80 = 128. With the third molars there are
  # four more posteriors, so 48 + 100 = 148.
  expect_identical(unname(dmfs(chart_of(list()), third_molars = FALSE)[["n_surfaces"]]), 128)
  expect_identical(unname(dmfs(chart_of(list()))[["n_surfaces"]]), 148)
  expect_length(caries_surfaces_of("11"), 4L)
  expect_length(caries_surfaces_of("16"), 5L)
})

test_that("a missing tooth contributes all of its surfaces", {
  chart <- chart_of(list(
    `16` = list(toothSelection = "none"), `11` = list(toothSelection = "none")
  ))
  expect_identical(unname(dmfs(chart)[["M"]]), 9)
})

test_that("a crown restores every surface of its tooth, a filling only its own", {
  crowned <- chart_of(list(`16` = list(restorationType = "crown")))
  expect_identical(unname(dmfs(crowned)[["F"]]), 5)

  filled <- chart_of(list(`16` = list(
    fillingSurfaces = list("occlusal", "mesial"), fillingMaterial = "composite",
    fillingSurfaceMaterials = list(occlusal = "composite", mesial = "composite")
  )))
  expect_identical(unname(dmfs(filled)[["F"]]), 2)
})

test_that("a surface that is both filled and carious is counted once, as decayed", {
  chart <- chart_of(list(`16` = list(
    caries = list("caries-occlusal"),
    fillingSurfaces = list("occlusal", "mesial"), fillingMaterial = "composite",
    fillingSurfaceMaterials = list(occlusal = "composite", mesial = "composite")
  )))
  counts <- dmfs(chart)
  expect_identical(unname(counts[c("D", "F", "DMFS")]), c(1, 1, 2))
})

test_that("a subcrown lesion decays the tooth but is not an anatomical surface", {
  # The engine's sixth surface is a position under a crown margin. It is not one
  # of the five the WHO surface count is defined over, and counting it would
  # make a crowned tooth capable of six decayed surfaces.
  chart <- chart_of(list(`16` = list(
    restorationType = "crown", caries = list("caries-subcrown")
  )))
  expect_identical(unname(dmft(chart)[["D"]]), 1)
  expect_identical(unname(dmfs(chart)[["D"]]), 0)
})

test_that("a veneer is not counted as a caries restoration", {
  # It is placed for appearance far more often than for caries, and the chart
  # does not record which. Counting it would inflate F with cosmetic dentistry.
  expect_identical(unname(dmft(chart_of(list(`11` = list(restorationType = "veneer"))))[["F"]]), 0)
  expect_identical(unname(dmft(chart_of(list(`11` = list(restorationType = "inlay"))))[["F"]]), 1)
})

test_that("the SiC Index is the mean of the highest third", {
  # Bratthall's own illustration of why it exists: a population mean that falls
  # while the burden of the affected group does not move.
  population <- c(rep(0, 20), 1, 2, 3, 5, 6, 7, 8, 9, 11, 12)
  expect_equal(mean(population), 64 / 30)
  # Thirty individuals, so the highest third is ten: 12, 11, 9, 8, 7, 6, 5, 3, 2, 1.
  expect_equal(as.numeric(sic_index(population)), 6.4)
  expect_identical(attr(sic_index(population), "n"), 10L)
})

test_that("the SiC Index rounds the third up and needs a population to have one", {
  # Ten individuals make a highest third of four, not three and a third.
  expect_identical(attr(sic_index(1:10), "n"), 4L)
  expect_equal(as.numeric(sic_index(1:10)), mean(c(10, 9, 8, 7)))

  expect_true(is.na(sic_index(c(1, 2))))
  expect_true(is.na(sic_index(numeric(0))))
  # A mouth with nothing assessable is removed before ranking rather than
  # treated as a zero, which would drag the highest third downward.
  expect_equal(as.numeric(sic_index(c(NA, 1:10))), as.numeric(sic_index(1:10)))
  expect_error(sic_index("twelve"), "numeric")
})

test_that("the two care indices differ exactly in whether a loss counts against them", {
  # One decayed, one filled, one extracted. The Care Index is 1 in 3 because
  # extraction is not care; the Restorative Index is 1 in 2 because it describes
  # only the teeth that are still there.
  chart <- chart_of(list(
    `16` = list(caries = list("caries-occlusal")),
    `26` = list(
      fillingSurfaces = list("occlusal"), fillingMaterial = "composite",
      fillingSurfaceMaterials = list(occlusal = "composite")
    ),
    `36` = list(toothSelection = "no-tooth-after-extraction")
  ))
  got <- care_index(chart)
  expect_equal(unname(got[["care_index"]]), 100 / 3)
  expect_equal(unname(got[["restorative_index"]]), 50)
})

test_that("a mouth with no caries experience has no care index, not a perfect one", {
  # Zero over zero is not 100%: an untouched mouth has not been treated well.
  got <- care_index(chart_of(list()))
  expect_true(is.na(got[["care_index"]]))
  expect_true(is.na(got[["restorative_index"]]))
})

test_that("treatment need counts caries and says so", {
  chart <- chart_of(list(
    `16` = list(caries = list("caries-occlusal", "caries-mesial")),
    `26` = list(pulpDx = "necrosis")
  ))
  got <- treatment_need(chart)
  expect_identical(unname(got[["teeth"]]), 1)
  expect_identical(unname(got[["surfaces"]]), 2)
  expect_equal(unname(got[["percent_of_teeth"]]), 100 / 32)

  # The necrotic pulp needs treatment and is deliberately not in this number;
  # it is a different diagnosis with a different threshold.
  expect_true("pulpNecrosis" %in% odontogram_diagnoses(chart)$key)
})

test_that("the ICDAS and CARS scales are counted apart", {
  # The same stored number is a depth on an unfilled surface and an activity
  # grade on a filled one. Pooling them would mix one lesion's depth with
  # another lesion's activity.
  chart <- chart_of(list(
    `16` = list(caries = list("caries-occlusal"), cariesSeverity = list(occlusal = 4)),
    `26` = list(
      caries = list("caries-occlusal"), cariesSeverity = list(occlusal = 4),
      fillingSurfaces = list("occlusal"), fillingMaterial = "composite",
      fillingSurfaceMaterials = list(occlusal = "composite")
    )
  ))
  got <- icdas_distribution(chart)
  expect_identical(got$icdas[got$score == "4"], 1L)
  expect_identical(got$cars[got$score == "4"], 1L)
})

test_that("a carious surface with no score is unscored, not sound", {
  # ICDAS 0 is a sound surface. This one is carious and unmeasured, and calling
  # it 0 would record an examination finding nobody made.
  chart <- chart_of(list(`16` = list(caries = list("caries-occlusal"))))
  got <- icdas_distribution(chart)
  expect_identical(got$icdas[got$score == "unscored"], 1L)
  expect_identical(got$icdas[got$score == "0"], 0L)
  expect_identical(sum(got$icdas) + sum(got$cars), 1L)
})

test_that("the Root Caries Index counts only teeth with exposed root", {
  # The denominator is the point: a root still covered by gingiva cannot decay,
  # so counting it would make a mouth with little recession look healthier.
  chart <- chart_of(list(
    `16` = list(rootCaries = "active", perio = list(pd = list(B = 3), gm = list(B = 3))),
    `26` = list(perio = list(pd = list(B = 3), gm = list(B = 2))),
    `36` = list(perio = list(pd = list(B = 3))),
    `46` = list(rootCaries = "active")
  ))
  got <- root_caries_index(chart)
  expect_identical(unname(got[["exposed"]]), 2)
  expect_identical(unname(got[["decayed"]]), 1)
  expect_equal(unname(got[["rci"]]), 50)
})

test_that("an arrested root lesion is still a root lesion", {
  # Katz's numerator is decayed root surfaces, and an arrested lesion is a
  # lesion: it records that the surface decayed, which is what the index counts.
  chart <- chart_of(list(
    `16` = list(rootCaries = "arrested", perio = list(pd = list(B = 3), gm = list(B = 3)))
  ))
  expect_equal(unname(root_caries_index(chart)[["rci"]]), 100)
})

test_that("a mouth with no recession has no Root Caries Index", {
  chart <- chart_of(list(`16` = list(perio = list(pd = list(B = 3)))))
  expect_true(is.na(root_caries_index(chart)[["rci"]]))
  expect_identical(unname(root_caries_index(chart)[["exposed"]]), 0)
})

test_that("every index refuses something that is not a chart", {
  for (f in list(dmft, dmfs, care_index, treatment_need, icdas_distribution, root_caries_index)) {
    expect_error(f(list(a = 1)))
  }
})
