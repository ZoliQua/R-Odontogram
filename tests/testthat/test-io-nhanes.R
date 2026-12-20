fixture <- function() {
  system.file("extdata", "nhanes-perio-synthetic.xpt", package = "odontogram")
}

site_rows <- function(chart) {
  sites <- odontogram_table(chart, level = "site")
  sites[is.finite(sites$pd), c("tooth", "site", "pd", "gm", "cal")]
}

test_that("the shipped transport file reads into one chart per participant", {
  skip_if_not_installed("foreign")
  read <- read_nhanes(fixture())
  expect_identical(names(read$charts), c("10001", "10002", "10003"))
  expect_true(all(vapply(read$charts, is_odontogram_chart, logical(1))))
})

test_that("universal tooth codes become FDI numbers", {
  mapping <- nhanes_teeth()
  expect_identical(nrow(mapping), 32L)
  lookup <- stats::setNames(mapping$fdi, mapping$universal)
  # Spot-checks against the codebook's own labels: 02 "Max R(2M)", 03
  # "Max R(1M)", 08 "Max R(CI)", 09 "Max L(CI)", 31 "Mnd R(2M)".
  expect_identical(unname(lookup[["02"]]), "17")
  expect_identical(unname(lookup[["03"]]), "16")
  expect_identical(unname(lookup[["08"]]), "11")
  expect_identical(unname(lookup[["09"]]), "21")
  expect_identical(unname(lookup[["30"]]), "46")
  expect_identical(unname(lookup[["31"]]), "47")
  expect_setequal(mapping$fdi, fdi_teeth())
})

test_that("every NHANES site letter lands on the right chart site", {
  # A distinct depth per letter, so the test pins which letter goes where and
  # not merely that all six sites were filled. Swapping two of them -- A and P
  # are the easy pair to transpose -- has to fail here.
  frame <- data.frame(
    SEQN = 1,
    OHX03PCS = 1, OHX03PCM = 2, OHX03PCD = 3,
    OHX03PCA = 4, OHX03PCL = 5, OHX03PCP = 6
  )
  sites <- site_rows(read_nhanes(frame)$charts[["1"]])
  depth <- stats::setNames(sites$pd, as.character(sites$site))
  expect_identical(depth[["MB"]], 1L)   # S, mesio-facial
  expect_identical(depth[["B"]], 2L)    # M, mid-facial
  expect_identical(depth[["DB"]], 3L)   # D, disto-facial
  expect_identical(depth[["ML"]], 4L)   # A, mesio-lingual
  expect_identical(depth[["L"]], 5L)    # L, mid-lingual
  expect_identical(depth[["DL"]], 6L)   # P, disto-lingual
})

test_that("attachment level is reproduced from the file, not recomputed", {
  skip_if_not_installed("foreign")
  read <- read_nhanes(fixture())
  sites <- site_rows(read$charts[["10001"]])
  # The fixture's distal site carries the reversed subtraction the codebook
  # states for distal sites: PC 5, CJ 3, LA -2. PC - CJ would be 2. The chart
  # must say -2, because the file does.
  distal <- sites[sites$tooth == "16" & sites$site == "DB", ]
  expect_identical(distal$pd, 5L)
  expect_identical(distal$cal, -2L)
  expect_identical(distal$gm, -7L)
})

test_that("cal equals the file's own LA at every charted site", {
  skip_if_not_installed("foreign")
  read <- read_nhanes(fixture())
  charted <- read$sites[read$sites$charted, ]
  for (i in seq_len(nrow(charted))) {
    row <- charted[i, ]
    chart <- read$charts[[row$seqn]]
    sites <- site_rows(chart)
    got <- sites[sites$tooth == row$fdi & sites$site == row$site, ]
    expect_identical(as.numeric(got$cal), row$LA,
                     info = paste(row$seqn, row$fdi, row$site))
  }
})

test_that("the cannot-be-assessed sentinel is missing, not a 99 mm pocket", {
  frame <- data.frame(SEQN = 1, OHX03PCM = 99, OHX03LAM = 99, OHX03PCS = 4,
                      OHX03LAS = 2)
  read <- read_nhanes(frame)
  sites <- site_rows(read$charts[["1"]])
  expect_identical(nrow(sites), 1L)
  expect_identical(as.character(sites$site), "MB")
  expect_false(any(sites$pd == 99))
  expect_identical(
    read$dropped$sites[read$dropped$reason == "no pocket depth recorded"], 1L
  )
})

test_that("a pocket depth of zero is dropped by default and counted once", {
  frame <- data.frame(SEQN = 1, OHX03PCM = 0, OHX03LAM = 0, OHX03PCS = 4,
                      OHX03LAS = 4)
  read <- read_nhanes(frame)
  reason <- "pocket depth of 0, which the schema forbids"
  expect_identical(read$dropped$sites[read$dropped$reason == reason], 1L)
  expect_identical(nrow(site_rows(read$charts[["1"]])), 1L)
  # Counted under exactly one reason. A zero is also below the schema's
  # minimum of 1 mm, so a reader that let it fall through to the bounds check
  # would report the same site twice and overstate how much it discarded.
  expect_identical(
    read$dropped$sites[
      read$dropped$reason == "outside the schema's millimetre bounds"
    ],
    0L
  )
  expect_identical(sum(read$dropped$sites), 1L)
})

test_that("a pocket depth of zero can be written as one, and says so", {
  frame <- data.frame(SEQN = 1, OHX03PCM = 0, OHX03LAM = 0)
  read <- read_nhanes(frame, zero_depth = "as_one")
  reason <- "pocket depth of 0, which the schema forbids"
  expect_identical(read$dropped$sites[read$dropped$reason == reason], 0L)
  sites <- site_rows(read$charts[["1"]])
  expect_identical(sites$pd, 1L)
  # The substitution moves the attachment level with it, because gm is
  # LA - PC and LA is unchanged.
  expect_identical(sites$cal, 0L)
})

test_that("the LA-versus-CJ disagreement is counted, not corrected", {
  skip_if_not_installed("foreign")
  read <- read_nhanes(fixture())
  distal <- read$disagreements[read$disagreements$letter == "D", ]
  expect_identical(distal$site, "DB")
  expect_identical(distal$comparable, 2L)
  expect_identical(distal$disagreeing, 1L)
  expect_identical(distal$mean_difference, -2)
  # Every other letter in the fixture follows PC - CJ.
  others <- read$disagreements[read$disagreements$letter != "D", ]
  expect_true(all(others$disagreeing == 0L))
})

test_that("a tooth the file does not carry is absent, not present and healthy", {
  frame <- data.frame(SEQN = 1, OHX03PCM = 3, OHX03LAM = 1)
  chart <- read_nhanes(frame)$charts[["1"]]
  expect_identical(names(chart$teeth), "16")
  sites <- odontogram_table(chart, level = "site")
  elsewhere <- sites[sites$tooth != "16", ]
  expect_true(all(is.na(elsewhere$pd)))
  expect_false(any(elsewhere$pd == 0, na.rm = TRUE))
})

test_that("a site with a depth but no attachment level gets no margin", {
  frame <- data.frame(SEQN = 1, OHX03PCM = 4)
  chart <- read_nhanes(frame)$charts[["1"]]
  expect_identical(chart$teeth[["16"]]$perio$pd$B, 4L)
  expect_null(chart$teeth[["16"]]$perio$gm)
  sites <- site_rows(chart)
  expect_identical(sites$pd, 4L)
  expect_identical(sites$gm, 0L)
})

test_that("a margin outside the schema's bounds is dropped and counted", {
  # LA - PC of -30 is below the schema's minimum of -10.
  frame <- data.frame(SEQN = 1, OHX03PCM = 4, OHX03LAM = -26, OHX03PCS = 4,
                      OHX03LAS = 4)
  read <- read_nhanes(frame)
  reason <- "outside the schema's millimetre bounds"
  expect_identical(read$dropped$sites[read$dropped$reason == reason], 1L)
  expect_identical(nrow(site_rows(read$charts[["1"]])), 1L)
})

test_that("examination status is carried through and not applied", {
  skip_if_not_installed("foreign")
  read <- read_nhanes(fixture())
  expect_true("OHDPDSTS" %in% names(read$status))
  expect_identical(read$status$OHDPDSTS, c(1, 1, 2))
  # Participant 10003 has a status of 2 and is still charted: filtering is the
  # analyst's decision, not the reader's.
  expect_true("10003" %in% names(read$charts))
})

test_that("read_nhanes() refuses input it cannot identify", {
  expect_error(read_nhanes(data.frame(OHX03PCM = 4)), "SEQN")
  expect_error(read_nhanes(data.frame(SEQN = 1, OTHER = 4)),
               "No NHANES periodontal columns")
  expect_error(read_nhanes(42), "path to a `.XPT` file or a data frame")
  expect_error(read_nhanes(c("a", "b")), "path to a `.XPT` file or a data frame")
})

test_that("the charts it produces work with the rest of the package", {
  skip_if_not_installed("foreign")
  read <- read_nhanes(fixture())
  expect_silent(perio_classification(read$charts[["10001"]]))
  expect_silent(bop_percent(read$charts[["10001"]]))
  expect_silent(extent_severity_index(read$charts[["10001"]]))
  clustering <- design_effect(read$charts, "pd", "site")
  expect_identical(clustering[["clusters"]], 3)
  expect_true(clustering[["units"]] > 0)
})
