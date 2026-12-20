chart_of <- function(teeth) suppressWarnings(odontogram_chart(
  list(version = "2.22", globals = list(), teeth = teeth), validate = "none"))

# The site-level table types its millimetre columns as integer, so a fixture
# that wrote 2 rather than 2L would fail on the type and not on the behaviour
# under test.
six_sites <- function(depth, margin = 0) {
  depth <- as.integer(depth)
  margin <- as.integer(margin)
  list(perio = list(
    pd = list(MB = depth, B = depth, DB = depth, ML = depth, L = depth,
              DL = depth),
    gm = list(MB = margin, B = margin, DB = margin, ML = margin, L = margin,
              DL = margin),
    bop = list("MB", "DL")
  ))
}

stat <- function(result, name) {
  result$summary$partial[result$summary$statistic == name]
}
full_stat <- function(result, name) {
  result$summary$full_mouth[result$summary$statistic == name]
}

test_that("the protocol table names every protocol partial_mouth() accepts", {
  protocols <- partial_mouth_protocols()
  expect_true(is.data.frame(protocols))
  expect_identical(
    sort(protocols$protocol),
    sort(c("nhanes-2009", "nhanes-1999", "half-mouth", "ramfjord",
           "ramfjord-full", "cpi"))
  )
  expect_true(all(protocols$sites_per_tooth >= 2L))
  expect_true(all(nzchar(protocols$source)))
})

test_that("the Ramfjord teeth resolve the source's own 11-versus-21 conflict", {
  # The cited source names the maxillary LEFT central incisor and numbers it
  # 11, which is the right one. The set is diagonal, so 21 is the tooth; this
  # test pins that decision rather than leaving it to a comment.
  teeth <- partial_mouth(chart_of(list(`16` = list())), "ramfjord")$teeth
  expect_identical(teeth, c("16", "21", "24", "36", "41", "44"))
  expect_false("11" %in% teeth)
})

test_that("a full-mouth protocol over a six-site chart changes nothing", {
  chart <- chart_of(list(`16` = six_sites(5, 2), `26` = six_sites(3)))
  result <- partial_mouth(chart, "nhanes-2009")
  expect_identical(result$summary$full_mouth, result$summary$partial)
  expect_true(all(result$summary$bias == 0))
  expect_identical(
    odontogram_table(result$chart, level = "site"),
    odontogram_table(chart, level = "site")
  )
})

test_that("a tooth outside the protocol becomes unexamined, not healthy", {
  chart <- chart_of(list(`16` = six_sites(7, 3), `17` = six_sites(7, 3)))
  result <- partial_mouth(chart, "ramfjord")
  sites <- odontogram_table(result$chart, level = "site")
  kept <- sites[sites$tooth == "16" & sites$site %in% c("MB", "B"), ]
  dropped <- sites[sites$tooth == "17", ]
  expect_true(all(is.finite(kept$pd)))
  expect_true(all(is.na(dropped$pd)))
  expect_true(all(is.na(dropped$cal)))
  expect_false(any(dropped$pd == 0, na.rm = TRUE))
  expect_identical(stat(result, "teeth_measured"), 1)
})

test_that("sites outside the protocol are dropped from bleeding too", {
  # Read the chart's own `bop` list rather than the site table: the table
  # reports a site that still carries a flag but has lost its depth, so a
  # leftover flag can hide there. MB is a Ramfjord site and DL is not.
  chart <- chart_of(list(`16` = six_sites(4)))
  expect_setequal(
    unlist(chart$teeth[["16"]]$perio$bop, use.names = FALSE), c("MB", "DL")
  )
  result <- partial_mouth(chart, "ramfjord")
  expect_identical(
    unlist(result$chart$teeth[["16"]]$perio$bop, use.names = FALSE), "MB"
  )
})

test_that("a tooth left with no flagged site keeps no empty bleeding list", {
  lingual_only <- list(perio = list(
    pd = list(MB = 3L, ML = 3L), bop = list("ML")
  ))
  chart <- chart_of(list(`16` = lingual_only))
  result <- partial_mouth(chart, "ramfjord")
  expect_null(result$chart$teeth[["16"]]$perio$bop)
  expect_identical(bop_percent(result$chart)[["bleeding"]], 0)
})

test_that("the restriction leaves everything that is not periodontal alone", {
  chart <- chart_of(list(
    `17` = c(six_sites(5), list(
      caries = list("caries-occlusal"),
      toothSelection = "tooth-base",
      restorationType = "filling"
    ))
  ))
  result <- partial_mouth(chart, "ramfjord")
  record <- result$chart$teeth[["17"]]
  expect_identical(unlist(record$caries, use.names = FALSE), "caries-occlusal")
  expect_identical(record$toothSelection, "tooth-base")
  expect_identical(record$restorationType, "filling")
  expect_null(record$perio)
})

test_that("explicit quadrants keep exactly those quadrants", {
  chart <- chart_of(stats::setNames(
    lapply(fdi_teeth(), function(...) six_sites(4)), fdi_teeth()
  ))
  result <- partial_mouth(chart, "half-mouth", quadrants = c(1, 3))
  expect_identical(result$quadrants, c(1L, 3L))
  expect_true(all(substr(result$teeth, 1L, 1L) %in% c("1", "3")))
  measured <- odontogram_table(result$chart, level = "site")
  measured <- measured[is.finite(measured$pd), ]
  expect_true(all(substr(as.character(measured$tooth), 1L, 1L) %in% c("1", "3")))
})

test_that("a quadrant pair must be one maxillary and one mandibular", {
  chart <- chart_of(list(`16` = six_sites(4)))
  expect_error(partial_mouth(chart, "half-mouth", quadrants = c(1, 2)),
               "one maxillary quadrant")
  expect_error(partial_mouth(chart, "half-mouth", quadrants = c(3, 4)),
               "one mandibular quadrant")
  expect_error(partial_mouth(chart, "half-mouth", quadrants = 1),
               "one maxillary quadrant")
  expect_error(partial_mouth(chart, "half-mouth", quadrants = c(NA, 3)),
               "one maxillary quadrant")
})

test_that("the random quadrant draw is reproducible and always reported", {
  chart <- chart_of(list(`16` = six_sites(4)))
  set.seed(42)
  first <- partial_mouth(chart, "half-mouth")$quadrants
  set.seed(42)
  second <- partial_mouth(chart, "half-mouth")$quadrants
  expect_identical(first, second)
  expect_length(first, 2L)
  expect_true(first[1L] %in% c(1L, 2L))
  expect_true(first[2L] %in% c(3L, 4L))
})

test_that("the quadrant draw reaches every maxillary-mandibular pair", {
  # A draw that is reproducible but constant would pass the test above while
  # introducing exactly the systematic bias randomisation exists to avoid.
  chart <- chart_of(list(`16` = six_sites(4)))
  drawn <- vapply(seq_len(200L), function(i) {
    set.seed(i)
    paste(partial_mouth(chart, "half-mouth")$quadrants, collapse = "-")
  }, character(1))
  expect_setequal(unique(drawn), c("1-3", "1-4", "2-3", "2-4"))
})

test_that("a tooth stripped of every site keeps no empty perio block", {
  # An empty `perio` list and an absent one read alike to every index, but
  # they do not serialise alike: the restricted chart would gain a `perio: {}`
  # the original never had.
  lingual_only <- list(perio = list(pd = list(ML = 5L, L = 5L)))
  chart <- chart_of(list(`16` = lingual_only))
  result <- partial_mouth(chart, "ramfjord")
  expect_null(result$chart$teeth[["16"]]$perio)
  expect_false("perio" %in% names(result$chart$teeth[["16"]]))
})

test_that("a fixed-tooth protocol reports no quadrants", {
  chart <- chart_of(list(`16` = six_sites(4)))
  expect_null(partial_mouth(chart, "ramfjord")$quadrants)
  expect_null(partial_mouth(chart, "cpi")$quadrants)
})

test_that("third molars are out of scope by default and can be put back", {
  chart <- chart_of(list(`18` = six_sites(6), `16` = six_sites(3)))
  without <- partial_mouth(chart, "nhanes-2009")
  with <- partial_mouth(chart, "nhanes-2009", third_molars = TRUE)
  expect_false("18" %in% without$teeth)
  expect_true("18" %in% with$teeth)
  expect_identical(stat(without, "max_pd"), 3)
  expect_identical(stat(with, "max_pd"), 6)
})

test_that("dropping the deepest sites underestimates extent", {
  # Deep lingual sites, shallow buccal ones. A two-site buccal protocol cannot
  # see the disease at all, and the bias must come out negative.
  deep_lingual <- list(perio = list(pd = list(
    MB = 2L, B = 2L, DB = 2L, ML = 8L, L = 8L, DL = 8L
  )))
  chart <- chart_of(list(`16` = deep_lingual, `21` = deep_lingual))
  result <- partial_mouth(chart, "ramfjord")
  expect_identical(full_stat(result, "pct_pd_ge6"), 50)
  expect_identical(stat(result, "pct_pd_ge6"), 0)
  bias <- result$summary$bias[result$summary$statistic == "pct_pd_ge6"]
  expect_lt(bias, 0)
})

test_that("relative bias is NA against a full-mouth value of zero", {
  shallow <- list(perio = list(pd = list(MB = 2L, B = 2L, DB = 2L)))
  chart <- chart_of(list(`16` = shallow, `21` = shallow))
  result <- partial_mouth(chart, "ramfjord")
  row <- result$summary[result$summary$statistic == "pct_pd_ge6", ]
  expect_identical(row$full_mouth, 0)
  expect_identical(row$bias, 0)
  # NA, not NaN. `is.na(NaN)` is TRUE, so a test written with `is.na()` alone
  # would accept a 0/0 division and call it a missing value.
  expect_identical(row$relative_bias, NA_real_)
  expect_false(is.nan(row$relative_bias))
})

test_that("a mouth with no readings at all yields NA, not zero", {
  chart <- chart_of(list(`16` = list(), `21` = list()))
  result <- partial_mouth(chart, "ramfjord")
  expect_identical(stat(result, "sites_measured"), 0)
  expect_true(is.na(stat(result, "mean_pd")))
  expect_true(is.na(stat(result, "mean_cal")))
  expect_true(is.na(stat(result, "pct_pd_ge4")))
})

test_that("every index can be recomputed on the restricted chart", {
  chart <- read_odontogram(system.file(
    "extdata", "periodontal-record.json", package = "odontogram"
  ))
  result <- partial_mouth(chart, "ramfjord")
  expect_true(is_odontogram_chart(result$chart))
  expect_silent(perio_classification(result$chart))
  expect_silent(cpi_sextants(result$chart))
  expect_silent(cpi_modified(result$chart))
  expect_silent(bop_percent(result$chart))
  # Restricting the periodontal block must not disturb the caries indices.
  expect_identical(dmft(result$chart), dmft(chart))
})

test_that("partial_mouth() rejects what is not a chart or not a protocol", {
  chart <- chart_of(list(`16` = six_sites(4)))
  expect_error(partial_mouth(list(), "ramfjord"))
  expect_error(partial_mouth(chart, "no-such-protocol"))
  expect_error(partial_mouth(chart, "ramfjord", third_molars = "yes"))
})
