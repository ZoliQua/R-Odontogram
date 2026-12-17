# The WHO Community Periodontal Index, by sextant.
#
# Three things can go wrong in a sextant index and all three are tested here:
# which teeth make a sextant scorable, what the worst finding in it is, and
# what happens when nobody probed it. The last one is the trap: a quiet
# sextant and an unexamined sextant both look like "no findings" and only one
# of them is a zero.
#
# The presence tests are the point of the file. CPI needs its own definition
# of "present" and the package already held five others, so each presence test
# asserts the CPI answer AND contrasts it with `present_teeth()`, the
# periodontal rule it would be most tempting to reuse. A test that only
# asserted the CPI answer would still pass if someone routed this index
# through the wrong rule and the two happened to agree on that fixture.

chart_of <- function(teeth) {
  suppressWarnings(odontogram_chart(
    list(version = "2.22", globals = list(), teeth = teeth),
    validate = "none"
  ))
}

# Sextant 1 without third molars is 17, 16, 15, 14. These helpers keep every
# test to one moving part: 16 carries the finding, 15 keeps the sextant
# scorable, and nothing else in the sextant is touched.
sx <- function(chart, n = 1L) cpi_sextants(chart)[n, ]

at_16 <- function(...) {
  chart_of(list(`16` = list(...), `15` = list()))
}

probed <- function(pd, ...) {
  list(perio = list(pd = list(MB = pd), ...))
}

gone <- function() list(toothSelection = "no-tooth-after-extraction")

test_that("a probed sextant with nothing wrong is code 0", {
  got <- sx(at_16(perio = list(pd = list(MB = 3))))
  expect_identical(got$code, 0L)
  expect_false(got$excluded)
  expect_identical(got$sites_probed, 1L)
})

test_that("bleeding is code 1", {
  got <- sx(at_16(perio = list(pd = list(MB = 3), bop = list("MB"))))
  expect_identical(got$code, 1L)
  expect_true(got$bleeding)
})

test_that("calculus is code 2 and outranks bleeding", {
  got <- sx(at_16(
    calculus = TRUE,
    perio = list(pd = list(MB = 3), bop = list("MB"))
  ))
  expect_identical(got$code, 2L)
  expect_true(got$calculus)
  expect_true(got$bleeding)
})

test_that("a 4 mm pocket is code 3 and a 5 mm pocket is still code 3", {
  expect_identical(sx(at_16(perio = list(pd = list(MB = 4))))$code, 3L)
  expect_identical(sx(at_16(perio = list(pd = list(MB = 5))))$code, 3L)
})

test_that("a 6 mm pocket is code 4", {
  expect_identical(sx(at_16(perio = list(pd = list(MB = 6))))$code, 4L)
  expect_identical(sx(at_16(perio = list(pd = list(MB = 9))))$code, 4L)
})

test_that("a pocket outranks calculus rather than the other way round", {
  # The sextant's score is its worst finding, so calculus beside a 5 mm pocket
  # must not pull the code back down to 2.
  got <- sx(at_16(calculus = TRUE, perio = list(pd = list(MB = 5))))
  expect_identical(got$code, 3L)
  expect_true(got$calculus)
})

test_that("the code is the worst finding in the sextant, not the last tooth read", {
  chart <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 6))),
    `15` = list(perio = list(pd = list(MB = 2))),
    `14` = list(perio = list(pd = list(MB = 2)))
  ))
  got <- sx(chart)
  expect_identical(got$code, 4L)
  expect_identical(got$max_pd, 6)
  expect_identical(got$sites_probed, 3L)
})

test_that("a sextant with two or more examinable teeth is scored", {
  expect_false(sx(at_16(perio = list(pd = list(MB = 3))))$excluded)
})

test_that("a sextant with one examinable tooth is excluded, and X is not a code", {
  chart <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 7))),
    `17` = gone(), `15` = gone(), `14` = gone()
  ))
  got <- sx(chart)
  expect_true(got$excluded)
  expect_true(is.na(got$code))
  expect_identical(got$teeth_present, 1L)
})

test_that("an extraction socket does not keep a sextant scorable", {
  # This is where CPI parts company with the periodontal presence rule, which
  # reads the 2017 extent denominator and counts a socket as a PRESENT
  # position. There is no tooth in a socket to probe, so CPI cannot count it.
  chart <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 3))),
    `17` = gone(), `15` = gone(), `14` = gone()
  ))
  expect_true(sx(chart)$excluded)
  expect_identical(sx(chart)$teeth_present, 1L)
  # The contrast that makes the test bind: the rule next door says four.
  upper_right <- intersect(
    present_teeth(chart, third_molars = FALSE),
    c("17", "16", "15", "14")
  )
  expect_length(upper_right, 4L)
})

test_that("an unerupted tooth does not keep a sextant scorable", {
  chart <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 3))),
    `17` = list(toothSelection = "tooth-under-gum"),
    `15` = list(toothSelection = "tooth-under-gum"),
    `14` = list(toothSelection = "tooth-under-gum")
  ))
  expect_true(sx(chart)$excluded)
  expect_identical(sx(chart)$teeth_present, 1L)
  expect_length(
    intersect(present_teeth(chart, third_molars = FALSE), c("17", "16", "15", "14")),
    4L
  )
})

test_that("an implant is neither counted nor scored", {
  # An implant is present and has a probeable sulcus, which is exactly why it
  # is excluded: peri-implant probing is a different index with different
  # thresholds. An 8 mm sulcus on an implant must not read as CPI code 4.
  chart <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 3))),
    `15` = list(perio = list(pd = list(MB = 3))),
    `17` = list(toothSelection = "implant", perio = list(pd = list(MB = 8))),
    `14` = gone()
  ))
  got <- sx(chart)
  expect_identical(got$code, 0L)
  expect_identical(got$teeth_present, 2L)
  expect_identical(got$max_pd, 3)
})

test_that("a milk tooth is examinable", {
  chart <- chart_of(list(
    `16` = list(toothSelection = "milktooth", perio = list(pd = list(MB = 4))),
    `15` = list(toothSelection = "milktooth")
  ))
  got <- sx(chart)
  expect_false(got$excluded)
  expect_identical(got$code, 3L)
})

test_that("a scorable sextant nobody probed has no code, not a code of zero", {
  got <- sx(chart_of(list(`16` = list(), `15` = list())))
  expect_true(is.na(got$code))
  expect_false(got$excluded)
  expect_identical(got$sites_probed, 0L)
  expect_true(is.na(got$max_pd))
})

test_that("calculus without probing reports the finding but still no code", {
  # The sextant is known to be at least a 2 and might be a 3 or a 4. Returning
  # 2 would claim the pockets were ruled out; returning 0 would claim health.
  got <- sx(at_16(calculus = TRUE))
  expect_true(is.na(got$code))
  expect_true(got$calculus)
  expect_identical(got$sites_probed, 0L)
})

test_that("excluded and unexamined are different states, not one NA", {
  chart <- chart_of(list(
    `16` = list(), `15` = list(),
    `26` = list(), `27` = gone(), `25` = gone(), `24` = gone()
  ))
  got <- cpi_sextants(chart)
  unexamined <- got[got$sextant == 1L, ]
  excluded <- got[got$sextant == 3L, ]
  expect_true(is.na(unexamined$code) && !unexamined$excluded)
  expect_true(is.na(excluded$code) && excluded$excluded)
})

test_that("bleeding on an unprobed site is not counted, as in bop_percent", {
  got <- sx(at_16(perio = list(pd = list(MB = 3), bop = list("MB", "DB", "B"))))
  expect_identical(got$sites_probed, 1L)
  expect_identical(got$code, 1L)
})

test_that("third molars are out of scope by default", {
  chart <- chart_of(list(
    `18` = list(perio = list(pd = list(MB = 8))),
    `17` = gone(), `16` = gone(), `15` = gone(), `14` = gone()
  ))
  default <- sx(chart)
  expect_true(default$excluded)
  expect_identical(default$teeth_present, 0L)
  included <- cpi_sextants(chart, third_molars = TRUE)[1L, ]
  expect_identical(included$teeth_present, 1L)
})

test_that("every mouth yields exactly six sextants in order", {
  got <- cpi_sextants(chart_of(list()))
  expect_identical(nrow(got), 6L)
  expect_identical(got$sextant, 1:6)
})

test_that("an empty document scores nothing anywhere", {
  # Every position is unrecorded, so every position holds a tooth and no
  # sextant is excluded -- but nothing was probed, so nothing has a code.
  got <- cpi_sextants(chart_of(list()))
  expect_true(all(is.na(got$code)))
  expect_false(any(got$excluded))
  expect_true(all(got$sites_probed == 0L))
})

test_that("third_molars must be a flag", {
  chart <- chart_of(list())
  expect_error(cpi_sextants(chart, third_molars = "yes"), "must be TRUE or FALSE")
  expect_error(cpi_sextants(chart, third_molars = NA), "must be TRUE or FALSE")
})

# ---------------------------------------------------------------------------
# The index-tooth protocols.
#
# These exist because the protocol decides which teeth are read, and reading
# fewer teeth finds less disease. Each test puts the finding on a tooth that
# one protocol reads and another does not, so a protocol that quietly read the
# wrong set would fail rather than agree by luck.

test_that("index recording reads the index teeth and not their neighbours", {
  # Sextant 1 is 17, 16, 15, 14; its index teeth are 17 and 16. The pocket is
  # on 15, which the full-mouth protocol reads and the index protocol does not.
  chart <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 3))),
    `17` = list(perio = list(pd = list(MB = 3))),
    `15` = list(perio = list(pd = list(MB = 7)))
  ))
  expect_identical(sx(chart)$code, 4L)
  expect_identical(cpi_sextants(chart, teeth = "index")[1L, ]$code, 0L)
})

test_that("calculus is read only on the teeth the protocol scores", {
  chart <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 3))),
    `15` = list(calculus = TRUE, perio = list(pd = list(MB = 3)))
  ))
  expect_identical(sx(chart)$code, 2L)
  index <- cpi_sextants(chart, teeth = "index")[1L, ]
  expect_identical(index$code, 0L)
  expect_false(index$calculus)
})

test_that("the under-20 set drops the second molars", {
  # This is the whole point of the shorter set: false pockets around erupting
  # second molars. A 7 mm reading on 17 is a code 4 to the ten-tooth protocol
  # and invisible to the six-tooth one.
  chart <- chart_of(list(
    `17` = list(perio = list(pd = list(MB = 7))),
    `16` = list(perio = list(pd = list(MB = 3))),
    `15` = list()
  ))
  expect_identical(cpi_sextants(chart, teeth = "index")[1L, ]$code, 4L)
  expect_identical(cpi_sextants(chart, teeth = "index-under-20")[1L, ]$code, 0L)
})

test_that("a qualifying sextant with no index tooth is read from the rest", {
  # Two teeth present, so the sextant qualifies for examination, but both of
  # its index teeth are gone. WHO 2013 s1.5.5.3 says to examine all the teeth
  # present in that sextant instead and take the highest score, so this is a
  # code 4 read off 15 and 14 -- neither of which is an index tooth.
  chart <- chart_of(list(
    `17` = gone(), `16` = gone(),
    `15` = list(perio = list(pd = list(MB = 7))),
    `14` = list(perio = list(pd = list(MB = 7)))
  ))
  got <- cpi_sextants(chart, teeth = "index")[1L, ]
  expect_identical(got$code, 4L)
  expect_true(got$substituted)
  expect_false(got$excluded)
  expect_identical(got$teeth_present, 2L)
  expect_identical(got$teeth_scored, 2L)
})

test_that("substitution is flagged, so a substituted sextant is not mistaken
          for an index-tooth reading", {
  # Sextant 1 substitutes; sextant 2 has its index tooth (11) and does not.
  # The flag is what lets a reader tell the two rows apart, since both carry
  # a code and neither is excluded.
  chart <- chart_of(list(
    `17` = gone(), `16` = gone(),
    `15` = list(perio = list(pd = list(MB = 7))),
    `14` = list(),
    `11` = list(perio = list(pd = list(MB = 7)))
  ))
  got <- cpi_sextants(chart, teeth = "index")
  expect_true(got$substituted[[1L]])
  expect_false(got$substituted[[2L]])
  expect_identical(got$code[[1L]], 4L)
  expect_identical(got$code[[2L]], 4L)
})

test_that("substitution does not rescue an excluded sextant", {
  # One tooth present, and it is not an index tooth. Substitution needs a
  # sextant "qualifying for examination", and an excluded one does not
  # qualify, so this stays X rather than being read off 15.
  chart <- chart_of(list(
    `17` = gone(), `16` = gone(), `14` = gone(),
    `15` = list(perio = list(pd = list(MB = 7)))
  ))
  got <- cpi_sextants(chart, teeth = "index")[1L, ]
  expect_true(got$excluded)
  expect_false(got$substituted)
  expect_true(is.na(got$code))
  expect_identical(got$teeth_present, 1L)
})

test_that("a sextant keeping one paired molar is read from it, not substituted", {
  # WHO pairs the two molars of a posterior sextant and gives a missing one no
  # replacement. 16 is gone but 17 remains, so the protocol reads 17 alone and
  # reports what 17 shows -- health -- rather than substituting its way to the
  # 7 mm pocket on 15. Reading all teeth finds that pocket, which is the
  # contrast that makes this test mean something.
  chart <- chart_of(list(
    `17` = list(perio = list(pd = list(MB = 3))), `16` = gone(),
    `15` = list(perio = list(pd = list(MB = 7))),
    `14` = list()
  ))
  got <- cpi_sextants(chart, teeth = "index")[1L, ]
  expect_identical(got$code, 0L)
  expect_false(got$substituted)
  expect_identical(got$teeth_scored, 1L)
  expect_identical(sx(chart)$code, 4L)
})

test_that("the two index protocols diverge on the same mouth through substitution", {
  # Sextant 1's index teeth are 17 and 16; under 20 it is 16 alone. With 16
  # gone, the ten-tooth protocol still has 17 to read and reports health; the
  # six-tooth protocol has nothing, substitutes, and finds the pocket on 15.
  # Same mouth, same function, 0 against 4.
  chart <- chart_of(list(
    `17` = list(perio = list(pd = list(MB = 3))), `16` = gone(),
    `15` = list(perio = list(pd = list(MB = 7))),
    `14` = list()
  ))
  ten <- cpi_sextants(chart, teeth = "index")[1L, ]
  six <- cpi_sextants(chart, teeth = "index-under-20")[1L, ]
  expect_identical(ten$code, 0L)
  expect_false(ten$substituted)
  expect_identical(six$code, 4L)
  expect_true(six$substituted)
})

test_that("substitution never fires when every tooth is already read", {
  # Under `teeth = "all"` a qualifying sextant has at least two teeth and all
  # of them are scored, so there is no sextant left for the rule to apply to.
  chart <- chart_of(list(
    `17` = gone(), `16` = gone(),
    `15` = list(perio = list(pd = list(MB = 7))),
    `14` = list(), `11` = gone(), `36` = gone()
  ))
  expect_false(any(cpi_sextants(chart)$substituted))
})

test_that("the exclusion rule counts teeth in the sextant, not index teeth", {
  # 17 and 16 are gone and 15 and 14 remain, so two teeth are present and the
  # sextant is not excluded even though nothing in it will be read.
  chart <- chart_of(list(
    `17` = gone(), `16` = gone(), `15` = list(), `14` = list()
  ))
  got <- cpi_sextants(chart, teeth = "index")[1L, ]
  expect_false(got$excluded)
  expect_identical(got$teeth_present, 2L)
})

test_that("both published index sets are the ones Ainamo and WHO name", {
  # The ten are in Ainamo, Nordblad & Kallio (1984) and in WHO 2013 Fig. 7,
  # which draws them as 17/16, 11, 26/27 above and 47/46, 31, 36/37 below.
  # The six are Ainamo 1984 alone; the 2013 manual does not carry them.
  expect_setequal(
    .cpi_index_teeth$index,
    c("17", "16", "11", "26", "27", "37", "36", "31", "46", "47")
  )
  expect_setequal(
    .cpi_index_teeth$`index-under-20`,
    c("16", "11", "26", "36", "31", "46")
  )
  # One index tooth per anterior sextant and two per posterior one.
  per_sextant <- vapply(
    .cpi_sextant_teeth,
    function(scope) length(intersect(scope, .cpi_index_teeth$index)),
    integer(1L)
  )
  expect_identical(unname(per_sextant), c(2L, 1L, 2L, 2L, 1L, 2L))
  # Neither set reaches a third molar.
  expect_false(any(is_third_molar(unlist(.cpi_index_teeth, use.names = FALSE))))
})

test_that("teeth must name a known protocol", {
  expect_error(cpi_sextants(chart_of(list()), teeth = "molars"), "arg")
})
