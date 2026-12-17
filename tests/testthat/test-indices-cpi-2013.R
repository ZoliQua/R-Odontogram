# The WHO 2013 modified CPI and loss of attachment.
#
# The risk this file is written against is not arithmetic. It is that the two
# CPI generations get confused for each other: a 2013 "2" is a pocket of 6 mm
# or more and a 1982 "2" is calculus, and nothing but a test will notice if
# one function starts answering for the other. So the scoring tests that can
# be contrasted with `cpi_sextants()` are, and the file ends with an explicit
# non-comparability test on a mouth built to make the two disagree.
#
# The second risk is that an absent tooth, an unprobed tooth and a healthy
# tooth all collapse into one answer. They are three states here and each gets
# its own test.

chart_of <- function(teeth) {
  suppressWarnings(odontogram_chart(
    list(version = "2.22", globals = list(), teeth = teeth),
    validate = "none"
  ))
}

gone <- function() list(toothSelection = "no-tooth-after-extraction")

# 16 carries the finding and 15 keeps sextant 1 scorable, as in the 1982 tests.
at_16 <- function(record) chart_of(list(`16` = record, `15` = list()))

tooth_row <- function(chart, tooth = "16") {
  scores <- cpi_modified(chart)
  scores[scores$tooth == tooth, ]
}

pd <- function(depth) list(perio = list(pd = list(MB = depth)))
pd_gm <- function(depth, margin) {
  list(perio = list(pd = list(MB = depth), gm = list(MB = margin)))
}


# ---- cpi_modified: shape ---------------------------------------------------

test_that("every tooth in the mouth gets a row, third molars included", {
  # The 2013 assessment form rules a grid from 18 to 28 and 48 to 38. That is
  # 32 positions, and it is the point of the "modified" index: the older one
  # sampled, this one does not.
  got <- cpi_modified(chart_of(list()))
  expect_identical(nrow(got), 32L)
  expect_true(all(c("18", "28", "38", "48") %in% got$tooth))
})

test_that("third molars can be dropped, and then it is 28 teeth", {
  got <- cpi_modified(chart_of(list()), third_molars = FALSE)
  expect_identical(nrow(got), 28L)
  expect_false(any(c("18", "28", "38", "48") %in% got$tooth))
})

test_that("rows come back in sextant order", {
  got <- cpi_modified(chart_of(list()))
  expect_identical(got$sextant, sort(got$sextant))
  expect_identical(unique(got$sextant), 1:6)
  expect_identical(got$tooth[[1L]], "18")
})

test_that("third_molars must be a flag", {
  expect_error(cpi_modified(chart_of(list()), third_molars = "yes"), "third_molars")
  expect_error(cpi_attachment_loss(chart_of(list()), third_molars = NA), "third_molars")
})


# ---- cpi_modified: the two scales ------------------------------------------

test_that("a probed tooth with nothing wrong scores zero on both scales", {
  got <- tooth_row(at_16(pd(3)))
  expect_identical(got$bleeding_code, 0L)
  expect_identical(got$pocket_code, 0L)
  expect_true(got$present)
  expect_identical(got$sites_probed, 1L)
})

test_that("bleeding and pocketing are independent scores", {
  # A tooth that bleeds through a shallow sulcus is 1 on one scale and 0 on
  # the other. In the 1982 index this single tooth collapses to one number.
  chart <- at_16(list(perio = list(pd = list(MB = 3), bop = list("MB"))))
  got <- tooth_row(chart)
  expect_identical(got$bleeding_code, 1L)
  expect_identical(got$pocket_code, 0L)
  expect_identical(cpi_sextants(chart)[1L, ]$code, 1L)
})

test_that("a deep pocket without bleeding scores on the pocket scale alone", {
  got <- tooth_row(at_16(pd(7)))
  expect_identical(got$bleeding_code, 0L)
  expect_identical(got$pocket_code, 2L)
})

test_that("the pocket bands are 4-5 mm and 6 mm or more", {
  expect_identical(tooth_row(at_16(pd(3)))$pocket_code, 0L)
  expect_identical(tooth_row(at_16(pd(4)))$pocket_code, 1L)
  expect_identical(tooth_row(at_16(pd(5)))$pocket_code, 1L)
  expect_identical(tooth_row(at_16(pd(6)))$pocket_code, 2L)
  expect_identical(tooth_row(at_16(pd(9)))$pocket_code, 2L)
})

test_that("the deepest site on the tooth sets the code, not the last one read", {
  chart <- at_16(list(perio = list(pd = list(MB = 2, DB = 7, ML = 3))))
  got <- tooth_row(chart)
  expect_identical(got$pocket_code, 2L)
  expect_identical(got$max_pd, 7)
})

test_that("bleeding on an unprobed site is not counted, as in bop_percent", {
  chart <- at_16(list(perio = list(pd = list(MB = 3), bop = list("DL"))))
  got <- tooth_row(chart)
  expect_identical(got$bleeding_code, 0L)
  expect_false(got$bleeding)
})

test_that("calculus moves no 2013 code, because the manual removed it", {
  # The sharpest contrast between the two generations. The same tooth is a
  # code 2 under the 1982 index and health under the 2013 one.
  chart <- at_16(list(perio = list(pd = list(MB = 3)), calculus = TRUE))
  got <- tooth_row(chart)
  expect_identical(got$bleeding_code, 0L)
  expect_identical(got$pocket_code, 0L)
  expect_identical(cpi_sextants(chart)[1L, ]$code, 2L)
})


# ---- cpi_modified: absent, unexamined, excluded ----------------------------

test_that("an absent tooth is not present and has no codes", {
  got <- tooth_row(chart_of(list(`16` = gone(), `15` = list())))
  expect_false(got$present)
  expect_true(is.na(got$bleeding_code))
  expect_true(is.na(got$pocket_code))
  expect_identical(got$sites_probed, 0L)
})

test_that("a present but unprobed tooth has no codes either, and is not zero", {
  # The trap the whole file exists for: X and an unexamined tooth both look
  # like "no finding" and only one of them means the tooth was looked at.
  got <- tooth_row(chart_of(list(`16` = list(), `15` = list())))
  expect_true(got$present)
  expect_identical(got$sites_probed, 0L)
  expect_true(is.na(got$pocket_code))
})

test_that("present and absent are distinguishable even though both score NA", {
  chart <- chart_of(list(`16` = gone(), `17` = list()))
  scores <- cpi_modified(chart)
  absent <- scores[scores$tooth == "16", ]
  unprobed <- scores[scores$tooth == "17", ]
  expect_true(is.na(absent$pocket_code) && is.na(unprobed$pocket_code))
  expect_false(absent$present)
  expect_true(unprobed$present)
})

test_that("an unerupted tooth and an extraction socket are both absent", {
  for (selection in c("unerupted", "socket-after-extraction")) {
    got <- tooth_row(chart_of(list(`16` = list(toothSelection = selection))))
    expect_false(got$present, info = selection)
    expect_true(is.na(got$pocket_code), info = selection)
  }
})

test_that("an implant is absent to this index, as it is to cpi_sextants", {
  # Not because nothing is there, but because something is: peri-implant
  # probing is a different index and peri_implant_status() carries it.
  chart <- chart_of(list(
    `16` = list(toothSelection = "implant", perio = list(pd = list(MB = 7)))
  ))
  got <- tooth_row(chart)
  expect_false(got$present)
  expect_true(is.na(got$pocket_code))
})

test_that("a socket carrying probing depths still scores nothing", {
  # This is the sixth-definition-of-present problem made concrete, and it is
  # the one case where reusing the periodontal rule would silently produce a
  # finding. The 2017 extent denominator counts an extraction socket and an
  # unerupted tooth as PRESENT positions, so `perio_sites_table()` hands back
  # their sites and a depth of 7 mm is sitting right there. CPI cannot probe a
  # socket or a tooth that has not erupted, so both must come back NA however
  # much depth is recorded against them.
  chart <- chart_of(list(
    `16` = list(
      toothSelection = "socket-after-extraction",
      perio = list(pd = list(MB = 7))
    ),
    `17` = list(
      toothSelection = "unerupted",
      perio = list(pd = list(MB = 7))
    )
  ))
  expect_identical(nrow(perio_sites_table(chart)), 2L)

  scores <- cpi_modified(chart)
  for (tooth in c("16", "17")) {
    got <- scores[scores$tooth == tooth, ]
    expect_false(got$present, info = tooth)
    expect_identical(got$sites_probed, 1L, info = tooth)
    expect_true(is.na(got$pocket_code), info = tooth)
    expect_true(is.na(got$bleeding_code), info = tooth)
  }
})

test_that("a milk tooth is examinable", {
  got <- tooth_row(chart_of(list(`16` = list(toothSelection = "milktooth"))))
  expect_true(got$present)
})


# ---- cpi_attachment_loss: the bands ----------------------------------------

cal_at_16 <- function(depth, margin = 0) {
  cpi_attachment_loss(chart_of(list(
    `16` = pd_gm(depth, margin), `15` = list()
  )))[1L, ]
}

test_that("the five attachment bands are 0-3, 4-5, 6-8, 9-11 and 12 or more", {
  expect_identical(cal_at_16(3)$code, 0L)
  expect_identical(cal_at_16(4)$code, 1L)
  expect_identical(cal_at_16(5)$code, 1L)
  expect_identical(cal_at_16(6)$code, 2L)
  expect_identical(cal_at_16(8)$code, 2L)
  expect_identical(cal_at_16(9)$code, 3L)
  expect_identical(cal_at_16(11)$code, 3L)
  expect_identical(cal_at_16(12)$code, 4L)
  expect_identical(cal_at_16(15)$code, 4L)
})

test_that("attachment level is pocket depth plus recession, not depth alone", {
  # 3 mm of pocket over 3 mm of recession is 6 mm of attachment loss, which is
  # a code 2 -- while the pocket itself would not score at all.
  got <- cal_at_16(3, margin = 3)
  expect_identical(got$max_cal, 6)
  expect_identical(got$code, 2L)
  expect_identical(cpi_modified(chart_of(list(
    `16` = pd_gm(3, 3), `15` = list()
  )))[3L, ]$pocket_code, 0L)
})

test_that("the worst site in the sextant sets the code", {
  chart <- chart_of(list(
    `16` = pd_gm(3, 0), `17` = pd_gm(9, 3), `15` = list()
  ))
  got <- cpi_attachment_loss(chart)[1L, ]
  expect_identical(got$max_cal, 12)
  expect_identical(got$code, 4L)
})


# ---- cpi_attachment_loss: which teeth ---------------------------------------

test_that("the index teeth are read by default and their neighbours are not", {
  # 15 is not an index tooth. Under the default it contributes nothing; under
  # "all" it sets the code. Same mouth, 0 against 4.
  chart <- chart_of(list(
    `16` = pd_gm(3, 0), `17` = pd_gm(3, 0),
    `15` = pd_gm(13, 0), `14` = list()
  ))
  expect_identical(cpi_attachment_loss(chart)[1L, ]$code, 0L)
  expect_identical(cpi_attachment_loss(chart, teeth = "all")[1L, ]$code, 4L)
})

test_that("a sextant keeping one paired index molar is read from it alone", {
  chart <- chart_of(list(
    `17` = pd_gm(3, 0), `16` = gone(), `15` = pd_gm(13, 0), `14` = list()
  ))
  got <- cpi_attachment_loss(chart)[1L, ]
  expect_identical(got$code, 0L)
  expect_identical(got$teeth_scored, 1L)
  expect_false(got$substituted)
})

test_that("a qualifying sextant with no index tooth is substituted and flagged", {
  chart <- chart_of(list(
    `17` = gone(), `16` = gone(), `15` = pd_gm(13, 0), `14` = list()
  ))
  got <- cpi_attachment_loss(chart)[1L, ]
  expect_identical(got$code, 4L)
  expect_true(got$substituted)
  expect_false(got$excluded)
})

test_that("substitution does not rescue an excluded sextant", {
  chart <- chart_of(list(
    `18` = gone(), `17` = gone(), `16` = gone(), `14` = gone(),
    `15` = pd_gm(13, 0)
  ))
  got <- cpi_attachment_loss(chart)[1L, ]
  expect_true(got$excluded)
  expect_false(got$substituted)
  expect_true(is.na(got$code))
})

test_that("substitution never fires when every tooth is already read", {
  chart <- chart_of(list(`17` = gone(), `16` = gone(), `15` = pd_gm(13, 0)))
  expect_false(any(cpi_attachment_loss(chart, teeth = "all")$substituted))
})

test_that("third molars count toward the sextant by default here", {
  # The 2013 manual writes the sextants as 18-14 and so on, so 18 is in. The
  # 1982 function defaults the other way and that difference is deliberate.
  chart <- chart_of(list())
  expect_identical(cpi_attachment_loss(chart)$teeth_present[[1L]], 5L)
  expect_identical(cpi_sextants(chart)$teeth_present[[1L]], 4L)
})


# ---- cpi_attachment_loss: absent data ---------------------------------------

test_that("a scorable sextant nobody probed has no code, not a code of zero", {
  got <- cpi_attachment_loss(chart_of(list()))[1L, ]
  expect_true(is.na(got$code))
  expect_false(got$excluded)
  expect_identical(got$sites_probed, 0L)
})

test_that("excluded and unrecorded are different states", {
  chart <- chart_of(list(
    `18` = gone(), `17` = gone(), `16` = gone(), `15` = gone()
  ))
  got <- cpi_attachment_loss(chart)
  expect_true(got$excluded[[1L]])
  expect_false(got$excluded[[2L]])
  expect_true(is.na(got$code[[1L]]) && is.na(got$code[[2L]]))
})

test_that("every mouth yields exactly six sextants in order", {
  got <- cpi_attachment_loss(chart_of(list()))
  expect_identical(nrow(got), 6L)
  expect_identical(got$sextant, 1:6)
})


# ---- the two generations are not comparable --------------------------------

test_that("the 1982 and 2013 codes disagree on purpose, and in both directions", {
  # Calculus with a shallow sulcus: a 2 in 1982, health in 2013.
  calc <- chart_of(list(
    `16` = list(perio = list(pd = list(MB = 3)), calculus = TRUE),
    `15` = list()
  ))
  expect_identical(cpi_sextants(calc)[1L, ]$code, 2L)
  expect_identical(cpi_modified(calc)[3L, ]$pocket_code, 0L)

  # A 6 mm pocket: a 4 in 1982, a 2 in 2013. The same mouth, and the smaller
  # number is the worse finding -- which is why they never share a column.
  deep <- chart_of(list(`16` = pd_gm(6, 0), `15` = list()))
  expect_identical(cpi_sextants(deep)[1L, ]$code, 4L)
  expect_identical(cpi_modified(deep)[3L, ]$pocket_code, 2L)
})

test_that("teeth must name a known protocol", {
  expect_error(cpi_attachment_loss(chart_of(list()), teeth = "index-under-20"))
})

test_that("both functions refuse anything that is not a chart", {
  expect_error(cpi_modified(list()), "odontogram_chart")
  expect_error(cpi_attachment_loss(data.frame()), "odontogram_chart")
})
