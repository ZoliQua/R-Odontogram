# The periodontal indices.
#
# The CDC/AAP tests are written against the published criteria, one test per
# clause, because the 2012 update states thresholds rather than worked cases.
# The rest test the three places a periodontal index goes wrong: what its
# denominator is, what it does with an unexamined site, and whether it keeps
# implants apart from teeth.

chart_of <- function(teeth) {
  suppressWarnings(odontogram_chart(
    list(version = "2.22", globals = list(), teeth = teeth),
    validate = "none"
  ))
}

# A tooth with one interproximal site at a given depth and attachment level.
interproximal <- function(pd, cal) {
  list(perio = list(pd = list(MB = pd), gm = list(MB = cal - pd)))
}

test_that("bleeding is a share of the sites that were probed", {
  chart <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 3, B = 3, DB = 4), bop = list("MB", "DB")))
  ))
  got <- bop_percent(chart)
  expect_equal(unname(got[["bop_percent"]]), 66.7)
  expect_identical(unname(got[["charted"]]), 3)
})

test_that("bleeding marked on an unprobed site counts in neither half", {
  # It is a mark on a site nobody probed. Counting it in the numerator would let
  # %BOP exceed 100; counting it in the denominator would invent an examination.
  chart <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 3), bop = list("MB", "B", "DB")))
  ))
  got <- bop_percent(chart)
  expect_equal(unname(got[["bop_percent"]]), 100)
  expect_identical(unname(got[["charted"]]), 1)
  expect_identical(unname(got[["bleeding"]]), 1)
})

test_that("an unexamined mouth has no bleeding score, not a score of zero", {
  got <- bop_percent(chart_of(list()))
  expect_true(is.na(got[["bop_percent"]]))
  expect_identical(unname(got[["charted"]]), 0)
})

test_that("the CDC/AAP severe definition needs deep attachment loss AND a pocket", {
  # Two interproximal sites with CAL 6+ on different teeth, and at least one
  # site with PD 5+. The second clause is there to exclude a treated mouth, so
  # dropping it must change the answer.
  with_pocket <- chart_of(list(
    `16` = interproximal(pd = 5, cal = 6), `26` = interproximal(pd = 5, cal = 6)
  ))
  expect_identical(cdc_aap_case(with_pocket)$case, "severe")

  # The same attachment loss, treated: shallow pockets. Not severe.
  treated <- chart_of(list(
    `16` = interproximal(pd = 3, cal = 6), `26` = interproximal(pd = 3, cal = 6)
  ))
  expect_identical(cdc_aap_case(treated)$case, "moderate")
})

test_that("two deep sites on one tooth are one lesion, not a case", {
  # "Not on the same tooth" is the clause that makes the definitions describe a
  # mouth rather than a tooth.
  one_tooth <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 5, DB = 5), gm = list(MB = 1, DB = 1)))
  ))
  expect_identical(cdc_aap_case(one_tooth)$case, "none")

  two_teeth <- chart_of(list(
    `16` = interproximal(pd = 5, cal = 6), `26` = interproximal(pd = 5, cal = 6)
  ))
  expect_identical(cdc_aap_case(two_teeth)$case, "severe")
})

test_that("only interproximal sites count toward a CDC/AAP case", {
  # Mid-buccal recession is common and is not periodontitis. The definitions
  # exclude those sites, and a reader that pooled all six would call a mouth
  # with brushing recession diseased.
  buccal_only <- chart_of(list(
    `16` = list(perio = list(pd = list(B = 5), gm = list(B = 3))),
    `26` = list(perio = list(pd = list(B = 5), gm = list(B = 3)))
  ))
  expect_identical(cdc_aap_case(buccal_only)$case, "none")
  # The sites were charted, so this is a real "no periodontitis", not no data.
  expect_identical(cdc_aap_case(buccal_only)$sites_charted, 2L)
})

test_that("the CDC/AAP moderate definition is met by pockets alone", {
  # Two interproximal sites with PD 5+ on different teeth, with no attachment
  # loss at all: the OR branch of the moderate criteria.
  chart <- chart_of(list(
    `16` = interproximal(pd = 5, cal = 5), `26` = interproximal(pd = 5, cal = 5)
  ))
  got <- cdc_aap_case(chart)
  expect_identical(got$case, "moderate")
  expect_true(got$criteria[["pd_5_two_teeth"]])
})

test_that("the CDC/AAP mild definition needs attachment loss and a pocket", {
  mild <- chart_of(list(
    `16` = interproximal(pd = 4, cal = 3), `26` = interproximal(pd = 4, cal = 3)
  ))
  expect_identical(cdc_aap_case(mild)$case, "mild")

  # The same attachment loss with no pocket at all is below every threshold.
  expect_identical(
    cdc_aap_case(chart_of(list(
      `16` = interproximal(pd = 2, cal = 3), `26` = interproximal(pd = 2, cal = 3)
    )))$case,
    "none"
  )
})

test_that("the CDC/AAP tiers are applied in order and do not double-count", {
  # A severe mouth also satisfies the moderate and mild criteria. It is counted
  # once, as severe -- the 2012 update's total is the SUM of the three tiers.
  chart <- chart_of(list(
    `16` = interproximal(pd = 6, cal = 7), `26` = interproximal(pd = 6, cal = 7)
  ))
  got <- cdc_aap_case(chart)
  expect_identical(got$case, "severe")
  expect_true(got$criteria[["cal_4_two_teeth"]])
  expect_true(got$criteria[["cal_3_two_teeth"]])
})

test_that("third molars are out of the CDC/AAP scope by default", {
  # The NHANES protocol the definitions were validated against does not examine
  # them, so a mouth whose only deep sites are on third molars is not a case
  # under the protocol -- and is one if you say your protocol included them.
  chart <- chart_of(list(
    `18` = interproximal(pd = 5, cal = 6), `28` = interproximal(pd = 5, cal = 6)
  ))
  expect_identical(cdc_aap_case(chart)$case, NA_character_)
  expect_identical(cdc_aap_case(chart, third_molars = TRUE)$case, "severe")
})

test_that("an unexamined mouth has no CDC/AAP case", {
  got <- cdc_aap_case(chart_of(list()))
  expect_true(is.na(got$case))
  expect_identical(got$sites_charted, 0L)
})

test_that("the plaque control record is over the whole mouth, not the marks", {
  # The denominator is every surface the patient has to clean. Dividing by the
  # surfaces the examiner happened to mark would make a worse record look better.
  chart <- chart_of(list(`16` = list(plaque = list("mesial", "buccal"))))
  got <- plaque_control_record(chart)
  expect_identical(unname(got[["surfaces_available"]]), 32 * 4)
  expect_identical(unname(got[["surfaces_with_plaque"]]), 2)
  expect_equal(unname(got[["plaque_percent"]]), 2 / 128 * 100)
})

test_that("a missing tooth leaves the plaque denominator", {
  gone <- stats::setNames(rep(list(list(toothSelection = "none")), 16L), fdi_teeth()[1:16])
  got <- plaque_control_record(chart_of(gone))
  expect_identical(unname(got[["surfaces_available"]]), 16 * 4)

  edentulous <- stats::setNames(
    rep(list(list(toothSelection = "none")), 32L), fdi_teeth()
  )
  expect_true(is.na(plaque_control_record(chart_of(edentulous))[["plaque_percent"]]))
})

test_that("an extraction socket is still a present position", {
  # The published reduction counts only `none` and `implant` as absent, and this
  # index must make the same judgment the 2017 extent denominator makes.
  chart <- chart_of(list(`16` = list(toothSelection = "no-tooth-after-extraction")))
  expect_identical(unname(plaque_control_record(chart)[["surfaces_available"]]), 128)
})

test_that("the graded indices average over the surfaces that were graded", {
  # A surface the examiner did not grade is unknown. Averaging over all 128
  # would report an absence of plaque wherever there is an absence of data.
  chart <- chart_of(list(`16` = list(pi = list(mesial = 2, buccal = 1))))
  got <- plaque_index(chart)
  expect_equal(unname(got[["mean"]]), 1.5)
  expect_identical(unname(got[["graded"]]), 2)
  expect_identical(unname(got[["teeth"]]), 1)
})

test_that("an ungraded mouth has no index value", {
  expect_true(is.na(plaque_index(chart_of(list()))[["mean"]]))
  expect_true(is.na(gingival_index(chart_of(list()))[["mean"]]))
})

test_that("the gingival index reads its own field", {
  chart <- chart_of(list(`16` = list(pi = list(mesial = 1), gi = list(mesial = 3))))
  expect_equal(unname(plaque_index(chart)[["mean"]]), 1)
  expect_equal(unname(gingival_index(chart)[["mean"]]), 3)
})

test_that("the Mombelli indices see implants and the Silness-Löe ones do not", {
  # Different indices for different tissue. An implant has no periodontium, and
  # pooling the two would average a peri-implant score into a periodontal one.
  chart <- chart_of(list(
    `16` = list(toothSelection = "implant", mpi = list(mesial = 1), mbi = list(mesial = 2)),
    `26` = list(pi = list(mesial = 3), gi = list(mesial = 3))
  ))
  got <- peri_implant_indices(chart)
  expect_equal(unname(got$mpi[["mean"]]), 1)
  expect_equal(unname(got$mbi[["mean"]]), 2)
  expect_identical(got$implants, 1L)

  expect_equal(unname(plaque_index(chart)[["mean"]]), 3)
  expect_identical(unname(plaque_index(chart)[["teeth"]]), 1)
})

test_that("a mouth with no implant has no Mombelli index", {
  got <- peri_implant_indices(chart_of(list(`16` = list(pi = list(mesial = 2)))))
  expect_true(is.na(got$mpi[["mean"]]))
  expect_identical(got$implants, 0L)
})

test_that("furcation reports every graded entrance and the worst grade", {
  chart <- chart_of(list(
    `16` = list(furcation = list(mesial = 2, buccal = 1)),
    `26` = list(furcation = list(buccal = 4))
  ))
  got <- furcation_involvement(chart)
  expect_identical(nrow(got), 3L)
  expect_identical(attr(got, "max_grade"), 4)
})

test_that("an ungraded furcation is absent, not a grade of zero", {
  # Glickman's scale starts at I. There is no 0 on it, so a tooth with no graded
  # entrance must not appear with one.
  got <- furcation_involvement(chart_of(list(`16` = list(perio = list(pd = list(B = 3))))))
  expect_identical(nrow(got), 0L)
  expect_true(is.na(attr(got, "max_grade")))
})

test_that("the Cairo type is derived and the Miller class is read", {
  # RT1: buccal recession with no interproximal attachment loss. CAL is measured
  # from the CEJ, so "none" means the approximal attachment is at or coronal to
  # it -- here a 1 mm sulcus with a 1 mm pseudopocket margin.
  chart <- chart_of(list(
    `13` = list(
      perio = list(pd = list(B = 2, MB = 1, DB = 1), gm = list(B = 3, MB = -1, DB = -1)),
      millerClass = "i"
    )
  ))
  got <- recession_classes(chart)
  expect_identical(got$cairo, "RT1")
  expect_identical(got$miller, "i")
  expect_identical(got$recession_mm, 3)

  # A normal 2 mm approximal sulcus with the margin at the CEJ is 2 mm of
  # attachment level under this convention, and therefore RT2.
  normal_sulcus <- chart_of(list(
    `13` = list(perio = list(pd = list(B = 2, MB = 2, DB = 2), gm = list(B = 3)))
  ))
  expect_identical(recession_classes(normal_sulcus)$cairo, "RT2")
})

test_that("a tooth charted buccally only gets no Cairo type", {
  # An unprobed approximal site is not an approximal site with no attachment
  # loss. Reading it as zero would make every such tooth RT1 -- the most
  # favourable prognosis there is, from no measurement at all.
  chart <- chart_of(list(
    `13` = list(perio = list(pd = list(B = 2), gm = list(B = 3)))
  ))
  got <- recession_classes(chart)
  expect_identical(nrow(got), 1L)
  expect_true(is.na(got$cairo))
  expect_identical(got$recession_mm, 3)
})

test_that("the Cairo type turns on interproximal versus buccal attachment loss", {
  # RT2: interproximal loss present but no greater than the buccal loss.
  rt2 <- chart_of(list(`13` = list(perio = list(
    pd = list(B = 2, MB = 3, DB = 2), gm = list(B = 3, MB = 1)
  ))))
  expect_identical(recession_classes(rt2)$cairo, "RT2")

  # RT3: interproximal loss greater than the buccal loss.
  rt3 <- chart_of(list(`13` = list(perio = list(
    pd = list(B = 2, MB = 6, DB = 2), gm = list(B = 1, MB = 3)
  ))))
  expect_identical(recession_classes(rt3)$cairo, "RT3")
})

test_that("a tooth with no buccal recession has nothing to classify", {
  chart <- chart_of(list(`13` = list(perio = list(pd = list(B = 2, MB = 5), gm = list(MB = 2)))))
  expect_identical(nrow(recession_classes(chart)), 0L)
})

test_that("an unrecorded Miller class is NA, not a class of none", {
  # The class turns on the mucogingival junction and interdental bone, which a
  # probing record does not contain. Nobody made that judgment here.
  chart <- chart_of(list(`13` = list(perio = list(
    pd = list(B = 2, MB = 2), gm = list(B = 3)
  ))))
  expect_true(is.na(recession_classes(chart)$miller))

  recorded <- chart_of(list(`13` = list(
    perio = list(pd = list(B = 2, MB = 2), gm = list(B = 3)), millerClass = "none"
  )))
  expect_true(is.na(recession_classes(recorded)$miller))
})

test_that("peri-implant status is reported with the measurements behind it", {
  chart <- chart_of(list(`16` = list(
    toothSelection = "implant", periImplant = "mucositis",
    perio = list(pd = list(MB = 4, B = 3), bop = list("MB")),
    mbi = list(mesial = 2)
  )))
  got <- peri_implant_status(chart)
  expect_identical(got$status, "mucositis")
  expect_identical(got$max_pd, 4)
  expect_equal(got$bop_percent, 50)
  expect_equal(got$mbi_mean, 2)
})

test_that("an implant with no recorded status reports NA", {
  # The 2018 definition needs radiographic bone level against a baseline, which
  # no single chart holds. An absent judgment is not a finding of health.
  chart <- chart_of(list(`16` = list(toothSelection = "implant")))
  got <- peri_implant_status(chart)
  expect_identical(nrow(got), 1L)
  expect_true(is.na(got$status))
  expect_true(is.na(got$max_pd))
  expect_true(is.na(got$bop_percent))
})

test_that("a mouth with no implant has no peri-implant rows", {
  expect_identical(nrow(peri_implant_status(chart_of(list(`16` = list())))), 0L)
})

test_that("every periodontal index refuses something that is not a chart", {
  for (f in list(
    bop_percent, cdc_aap_case, plaque_control_record, plaque_index,
    gingival_index, peri_implant_indices, furcation_involvement,
    recession_classes, peri_implant_status
  )) {
    expect_error(f(list(a = 1)))
  }
})
