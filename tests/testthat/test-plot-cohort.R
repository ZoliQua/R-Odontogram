one_chart <- function(teeth = list()) {
  odontogram_chart(list(version = "2.22", globals = list(), teeth = teeth))
}

test_that("prevalence is a proportion of the teeth that were at risk", {
  charts <- list(
    one_chart(list(`16` = list(caries = list("caries-occlusal")))),
    one_chart(list(`16` = list())),
    # A tooth that is not there cannot be carious, and must not be counted as
    # a sound one either: it leaves BOTH sides of the fraction.
    one_chart(list(`16` = list(toothSelection = "none")))
  )
  table <- cohort_prevalence(charts, "decayed")
  row <- table[table$tooth == "16", ]
  expect_identical(row$n, 2L)
  expect_identical(row$k, 1L)
  expect_identical(row$prevalence, 0.5)

  # The same three charts, asked a different question: every one of them is in
  # the denominator, because a tooth is only recorded as missing by somebody
  # who looked.
  gone <- cohort_prevalence(charts, "missing")
  expect_identical(gone$n[gone$tooth == "16"], 3L)
  expect_identical(gone$k[gone$tooth == "16"], 1L)
})

test_that("a position nobody put at risk is NA, not zero", {
  charts <- list(one_chart(list(`16` = list(toothSelection = "none"))))
  table <- cohort_prevalence(charts, "decayed")
  row <- table[table$tooth == "16", ]
  expect_identical(row$n, 0L)
  expect_true(is.na(row$prevalence))
  # And it is drawn in the `absent` colour rather than at the pale end of the
  # ramp: "nobody had caries here" and "nobody had a tooth here" are different
  # findings.
  grob <- cohort_grob(charts, "decayed", absent = "#00ff00")
  entry <- Filter(function(e) identical(e$tooth, "16"), grob$drawn)[[1L]]
  expect_identical(entry$shapes[[1L]]$fill, "#00ff00")
})

test_that("an uncharted tooth counts as examined and sound", {
  # A chart records findings. A tooth nobody wrote anything about is a tooth
  # nobody found anything on -- dropping it from the denominator would inflate
  # every prevalence by exactly the examiners' diligence.
  table <- cohort_prevalence(list(one_chart(), one_chart()), "decayed")
  expect_true(all(table$n == 2L))
  expect_true(all(table$k == 0L))
  expect_true(all(table$prevalence == 0))
})

test_that("every position of the view is reported, in column order", {
  table <- cohort_prevalence(list(one_chart()), "decayed")
  expect_identical(nrow(table), 32L)
  expect_identical(table$tooth[1:3], c("18", "17", "16"))
  occlusal <- cohort_prevalence(list(one_chart()), "decayed", view = "occlusal")
  expect_identical(nrow(occlusal), 20L)
  expect_false("11" %in% occlusal$tooth)
})

test_that("a measure can be any function, and must answer one tooth at a time", {
  charts <- list(
    one_chart(list(`16` = list(mobility = "m2"))),
    one_chart(list(`16` = list()))
  )
  mobile <- cohort_prevalence(charts, function(record) {
    !is.na(json_scalar_chr(record[["mobility"]]))
  })
  expect_identical(mobile$prevalence[mobile$tooth == "16"], 0.5)
  expect_error(
    cohort_prevalence(charts, function(record) c(TRUE, FALSE)),
    "single TRUE, FALSE or NA"
  )
  expect_error(cohort_prevalence(charts, function(record) "yes"), "single TRUE")
  expect_error(cohort_prevalence(charts, "nonsense"), "must be a function or one of")
})

test_that("the heatmap colours the silhouette and nothing else", {
  charts <- c(
    replicate(3L, one_chart(list(`16` = list(caries = list("caries-occlusal")))),
              simplify = FALSE),
    list(one_chart(list(`16` = list())))
  )
  grob <- cohort_grob(charts, "decayed")
  entry <- Filter(function(e) identical(e$tooth, "16"), grob$drawn)[[1L]]
  # Only the outline survives: the finding layers, the pulp and the backdrop
  # would all compete with the colour that carries the information.
  expect_true(all(vapply(entry$shapes, function(s) {
    any(c(s$id, s$layers) %in% c("tooth-base", "milktooth-base", "implant-base"))
  }, logical(1L))))
  expect_identical(length(unique(vapply(entry$shapes, function(s) s$fill, character(1L)))), 1L)

  # Darker where the condition was commoner.
  darkness <- function(tooth) {
    e <- Filter(function(e) identical(e$tooth, tooth), grob$drawn)[[1L]]
    sum(grDevices::col2rgb(e$shapes[[1L]]$fill))
  }
  expect_lt(darkness("16"), darkness("17"))
  expect_identical(nrow(grob$labels), 32L)
  expect_identical(grob$prevalence$prevalence[grob$prevalence$tooth == "16"], 0.75)
})

test_that("the arguments are checked", {
  expect_error(cohort_prevalence(list()), "non-empty list")
  expect_error(cohort_prevalence(list(one_chart(), list())), "charts\\[\\[2\\]\\]")
  expect_error(cohort_grob(list(one_chart()), palette = "#ff0000"), "two or more colours")
})
