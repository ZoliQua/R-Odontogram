perio_chart <- function(teeth) {
  odontogram_chart(list(version = "2.22", globals = list(), teeth = teeth))
}

probed <- perio_chart(list(
  `16` = list(perio = list(
    pd = list(MB = 5L, B = 3L, DB = 6L, ML = 4L, L = 3L, DL = 5L),
    gm = list(MB = 2L, DB = 1L, ML = -1L),
    bop = list("MB", "DB")
  )),
  `15` = list(perio = list(pd = list(MB = 4L, B = 2L, DB = 3L))),
  `26` = list(toothSelection = "none"),
  `36` = list(perio = list(pd = list(MB = 7L, B = 4L, DB = 8L)))
))

test_that("the bands are the aspects of each arch, inner ones adjacent", {
  grob <- perio_grob(probed)
  expect_identical(
    names(grob$bands),
    c("upperbuccal", "upperlingual", "lowerlingual", "lowerbuccal")
  )
  # The two aspects that face each other across the occlusal plane are drawn
  # next to each other, which is how a printed chart reads.
  expect_identical(names(perio_grob(probed, arch = "upper")$bands),
                   c("upperbuccal", "upperlingual"))
  expect_identical(names(perio_grob(probed, aspects = "buccal")$bands),
                   c("upperbuccal", "lowerbuccal"))
})

test_that("the sites run left to right with mesial at the midline", {
  grob <- perio_grob(probed)
  columns <- grob$bands$upperbuccal$columns
  expect_true(all(diff(columns$x) > 0))

  order_in <- function(tooth) {
    columns$site[columns$tooth == tooth]
  }
  # Quadrant 1 is drawn on the left of the chart, so its mesial surface faces
  # right and comes LAST; quadrant 2 is the mirror.
  expect_identical(order_in("16"), c("DB", "B", "MB"))
  expect_identical(order_in("26"), c("MB", "B", "DB"))
  expect_identical(grob$bands$upperlingual$columns$site[
    grob$bands$upperlingual$columns$tooth == "16"], c("DL", "L", "ML"))
})

test_that("an unprobed site is a gap, never a zero", {
  grob <- perio_grob(probed)
  columns <- grob$bands$upperbuccal$columns
  charted <- columns[!is.na(columns$cal), ]
  expect_setequal(charted$tooth, c("16", "15"))
  # 15 was probed on three sites and 16 on six, of which three are buccal.
  expect_identical(nrow(charted), 6L)
  expect_true(all(is.na(columns$cal[columns$tooth == "14"])))

  # And the gap survives into the curve: a run needs two charted sites in a
  # row, so an isolated site draws a point and no line through its neighbours.
  runs <- curve_runs(c(1, 2, NA, 4, 5, 6, NA, 8))
  expect_identical(unname(lapply(runs, as.integer)), list(1:2, 4:6))
  expect_identical(curve_runs(c(NA_real_, NA_real_)), list())
})

test_that("the pocket curve is clinical attachment loss, the margin is gm", {
  grob <- perio_grob(probed)
  band <- grob$bands$upperbuccal
  columns <- band$columns
  site <- columns[columns$tooth == "16" & columns$site == "MB", ]
  # pd 5 with a 2 mm recession is 7 mm of attachment lost -- the measurement
  # that matters, as against probing depth, which moves when the gum does.
  expect_identical(site$cal, 7)
  expect_identical(site$gm, 2)

  # A coronal margin is NEGATIVE: a pseudopocket, where the gum has grown over
  # the crown rather than the attachment having been lost.
  lingual <- grob$bands$upperlingual$columns
  expect_identical(lingual$gm[lingual$tooth == "16" & lingual$site == "ML"], -1)
  expect_identical(lingual$cal[lingual$tooth == "16" & lingual$site == "ML"], 3)
})

test_that("the millimetre grid runs apically, which is arch-dependent", {
  grob <- perio_grob(probed)
  lines_of <- function(prefix) {
    hits <- Filter(function(g) grepl(paste0("^", prefix, "\\.grid\\.[0-9]"), g$name),
                   grob$children)
    vapply(hits, function(g) as.numeric(g$y[[1L]]), numeric(1L))
  }
  # The chart counts y downwards. The maxilla's roots are higher on the page,
  # so its grid is ABOVE its CEJ line; the mandible's is below.
  expect_true(all(lines_of("upperbuccal") < grob$bands$upperbuccal$base))
  expect_true(all(lines_of("lowerbuccal") > grob$bands$lowerbuccal$base))
  expect_identical(length(lines_of("upperbuccal")), 12L)
  expect_identical(length(lines_of("upperlingual")), 12L)

  shallow <- perio_grob(probed, mm_max = 6L)
  expect_identical(length(Filter(
    function(g) grepl("^upperbuccal\\.grid\\.[0-9]", g$name), shallow$children
  )), 6L)
})

test_that("a tooth that is not there keeps its column and draws nothing", {
  grob <- perio_grob(probed)
  columns <- grob$bands$upperbuccal$columns
  # 26 is charted as a gap. Its column has to stay, or every tooth distal to it
  # would shift and the chart would no longer line up with the arch.
  expect_identical(sum(columns$tooth == "26"), 3L)
  expect_true(all(is.na(columns$cal[columns$tooth == "26"])))
  expect_identical(length(Filter(
    function(g) grepl("^upperbuccal\\.tooth26\\.", g$name), grob$children
  )), 0L)
  expect_gt(length(Filter(
    function(g) grepl("^upperbuccal\\.tooth25\\.", g$name), grob$children
  )), 0L)
})

test_that("third molars can be left out, and the columns close up behind them", {
  with_eights <- perio_grob(probed)
  without <- perio_grob(probed, third_molars = FALSE)
  teeth_of <- function(grob) unique(grob$bands$upperbuccal$columns$tooth)
  expect_true(all(c("18", "28") %in% teeth_of(with_eights)))
  expect_false(any(c("18", "28") %in% teeth_of(without)))
  expect_identical(length(teeth_of(without)), 14L)
})

test_that("bleeding is marked only where a site was probed", {
  grob <- perio_grob(probed)
  dots <- Filter(function(g) identical(g$name, "upperbuccal.bop"), grob$children)
  expect_identical(length(dots), 1L)
  expect_identical(length(dots[[1L]]$x), 2L)
  # 15 bleeds nowhere, so the lower band of a chart with no bleeding has no
  # dots grob at all rather than an empty one.
  quiet <- perio_grob(perio_chart(list(
    `16` = list(perio = list(pd = list(MB = 3L, B = 3L, DB = 3L)))
  )))
  expect_identical(
    length(Filter(function(g) identical(g$name, "upperbuccal.bop"), quiet$children)),
    0L
  )
})

test_that("the chart's own colours can be overridden, by name only", {
  expect_true(all(c("cej", "margin", "pocket", "grid") %in% names(perio_colours())))
  grob <- perio_grob(probed, colours = c(cej = "#00ff00"))
  line <- Filter(function(g) identical(g$name, "upperbuccal.cej"), grob$children)[[1L]]
  expect_identical(line$gp$col, "#00ff00")
  expect_error(perio_grob(probed, colours = c("#00ff00")), "NAMED")
  expect_error(perio_grob(probed, colours = c(nonsense = "#00ff00")), "not colours")
})

test_that("a chart with nothing probed still draws its teeth and its grid", {
  # A blank perio chart is the form a clinician fills in. Refusing to draw one
  # would make the package useless for the moment it is most wanted.
  grob <- perio_grob(perio_chart(list()))
  expect_identical(length(grob$bands), 4L)
  expect_true(all(is.na(grob$bands$upperbuccal$columns$cal)))
  expect_gt(length(grob$children), 100L)
  expect_identical(
    length(Filter(function(g) grepl("^upperbuccal\\.pocket", g$name), grob$children)),
    0L
  )
})

test_that("the arguments are checked", {
  expect_error(perio_grob(list(teeth = list())), class = "error")
  expect_error(perio_grob(probed, mm_max = 0), "at least 1")
  expect_error(perio_grob(probed, mm_max = c(4, 5)), "single number")
  expect_error(perio_grob(probed, gap = -1), "non-negative")
  expect_error(perio_grob(probed, arch = "buccal"), class = "error")
  expect_error(perio_grob(probed, aspects = "mesial"), class = "error")
})
