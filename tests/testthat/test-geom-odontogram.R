test_that("the layer maps data rows onto the arch", {
  skip_if_not_installed("ggplot2")
  prevalence <- data.frame(
    tooth = c("16", "26", "36", "46"),
    value = c(0.1, 0.4, 0.7, 1),
    stringsAsFactors = FALSE
  )
  plot <- ggplot2::ggplot(prevalence, ggplot2::aes(tooth = tooth, fill = value)) +
    geom_odontogram()
  built <- ggplot2::ggplot_build(plot)
  data <- built$data[[1L]]
  expect_identical(nrow(data), 4L)
  expect_true(all(c("xmin", "xmax", "ymin", "ymax") %in% names(data)))

  # The maxilla is at the TOP of the panel. The artwork counts y downwards and
  # a ggplot panel counts it upwards, so the geom negates it -- without that,
  # every chart would come out with the lower arch above the upper.
  upper <- data[data$tooth %in% c("16", "26"), ]
  lower <- data[data$tooth %in% c("36", "46"), ]
  expect_gt(min(upper$ymin), max(lower$ymax))

  # And the columns run from the patient's right.
  expect_lt(
    data$xmin[data$tooth == "16"],
    data$xmin[data$tooth == "26"]
  )
  # The two arches are each centred rather than aligned column by column: a
  # lower molar is not the width of the upper one it occludes with, so their
  # columns cannot line up and the midlines are what has to.
  expect_lt(abs(data$xmin[data$tooth == "16"] - data$xmin[data$tooth == "46"]), 10)
})

test_that("it draws one path per tooth, with the mapped fill", {
  skip_if_not_installed("ggplot2")
  plot <- ggplot2::ggplot(
    data.frame(tooth = c("16", "17"), stringsAsFactors = FALSE),
    ggplot2::aes(tooth = tooth)
  ) + geom_odontogram(fill = "#123456") + coord_odontogram()
  drawn <- ggplot2::layer_grob(plot, i = 1L)[[1L]]
  expect_identical(length(drawn$children), 2L)
  expect_identical(substring(drawn$children[[1L]]$gp$fill, 1L, 7L), "#123456")
  expect_true(grepl("^tooth1", drawn$children[[1L]]$name))
})

test_that("an unknown tooth is refused by name", {
  skip_if_not_installed("ggplot2")
  plot <- ggplot2::ggplot(
    data.frame(tooth = c("16", "99"), stringsAsFactors = FALSE),
    ggplot2::aes(tooth = tooth)
  ) + geom_odontogram()
  expect_error(ggplot2::ggplot_build(plot), "99")

  # The anterior teeth have no occlusal drawing, and saying so is better than
  # silently dropping half the arch.
  occlusal <- ggplot2::ggplot(
    data.frame(tooth = "11", stringsAsFactors = FALSE),
    ggplot2::aes(tooth = tooth)
  ) + geom_odontogram(view = "occlusal")
  expect_error(ggplot2::ggplot_build(occlusal), "occlusal drawing")
})

test_that("the layout is shared with the grid drawing, not reinvented", {
  skip_if_not_installed("ggplot2")
  layout <- arch_outlines("front", 0.08, 0.3)
  grob <- cohort_grob(
    list(odontogram_chart(list(version = "2.22", globals = list(), teeth = list()))),
    arch_gap = 0.3
  )
  expect_identical(names(layout$drawn), grob$teeth$tooth)
  for (tooth in c("18", "11", "48")) {
    expect_equal(
      unname(layout$drawn[[tooth]]$clip),
      unname(Filter(function(e) identical(e$tooth, tooth), grob$drawn)[[1L]]$clip),
      tolerance = 1e-9
    )
  }
})
