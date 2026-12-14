chart_of <- function(teeth, ...) {
  odontogram_chart(
    utils::modifyList(list(version = "2.22", globals = list(), teeth = teeth), list(...)),
    validate = "error"
  )
}

test_that("every level gives a row for everything in the mouth", {
  chart <- chart_of(list(`16` = list(mobility = "m1")))
  expect_identical(nrow(odontogram_table(chart, "tooth")), 32L)
  expect_identical(nrow(odontogram_table(chart, "surface")), 32L * 5L)
  expect_identical(nrow(odontogram_table(chart, "site")), 32L * 6L)

  # `complete = FALSE` keeps only what the document carries.
  expect_identical(nrow(odontogram_table(chart, "tooth", complete = FALSE)), 1L)
  expect_identical(nrow(odontogram_table(chart, "surface", complete = FALSE)), 5L)
  expect_identical(nrow(odontogram_table(chart, "site", complete = FALSE)), 6L)
})

test_that("rows are in chart order, so a table and the chart agree", {
  chart <- chart_of(list(`36` = list(), `11` = list()))
  expect_identical(
    as.character(odontogram_table(chart, "tooth", complete = FALSE)$tooth),
    c("11", "36")
  )
  expect_identical(levels(odontogram_table(chart, "tooth")$tooth), fdi_teeth())
})

test_that("a column exists for every clinical axis, named after its payload field", {
  # The naming rule is mechanical and has no exceptions: a field added to a
  # future spec release arrives with a column name rather than needing one
  # invented for it. This is what proves there is no hand-kept mapping table
  # quietly going stale.
  columns <- names(odontogram_table(chart_of(list()), "tooth"))
  axes <- odontogram_axes()
  for (i in seq_len(nrow(axes))) {
    expected <- camel_to_snake(axes$field[i])
    if (identical(axes$kind[i], "set")) {
      members <- sub(paste0("^", axes$axis[i], "-"), "", axis_values(axes$axis[i])$value)
      expect_true(
        all(paste0(expected, "_", gsub("-", "_", members)) %in% columns),
        info = axes$axis[i]
      )
    } else {
      expect_true(expected %in% columns, info = axes$axis[i])
    }
  }
})

test_that("camel_to_snake is the one rule, applied the same way everywhere", {
  expect_identical(
    camel_to_snake(c("toothSelection", "cariesSeverity", "pulpDx", "pi", "mbi", "kg")),
    c("tooth_selection", "caries_severity", "pulp_dx", "pi", "mbi", "kg")
  )
})

test_that("an uncharted boolean axis is NA, never FALSE", {
  # A boolean axis is written only when it is charted. Reading its absence as
  # FALSE turns "not examined" into "examined and normal", which is how a
  # partial mouth becomes a clean bill of health.
  table <- odontogram_table(chart_of(list(`16` = list(calculus = TRUE), `17` = list())), "tooth")
  calculus <- table$calculus[match(c("16", "17"), as.character(table$tooth))]
  expect_identical(calculus, c(TRUE, NA))
  expect_false(any(table$calculus %in% FALSE))
})

test_that("a set that was written is exhaustive; one that was not says nothing", {
  table <- odontogram_table(
    chart_of(list(`16` = list(caries = list("caries-occlusal")), `17` = list())),
    "tooth"
  )
  row <- function(tooth) table[as.character(table$tooth) == tooth, ]
  expect_true(row("16")$caries_occlusal)
  expect_false(row("16")$caries_buccal)
  expect_true(is.na(row("17")$caries_occlusal))
})

test_that("an axis's skip value is NA by default and recoverable on request", {
  teeth <- list(`16` = list(mobility = "none"))
  expect_true(is.na(odontogram_table(chart_of(teeth), "tooth", complete = FALSE)$mobility))
  expect_identical(
    as.character(
      odontogram_table(chart_of(teeth), "tooth", include_skip = TRUE, complete = FALSE)$mobility
    ),
    "none"
  )
})

test_that("keratinized gingiva keeps a measured zero", {
  # The one field where 0 is a reading rather than an absence, and the
  # specification says so explicitly.
  table <- odontogram_table(chart_of(list(`16` = list(kg = 0L), `17` = list())), "tooth")
  kg <- table$keratinized_gingiva[match(c("16", "17"), as.character(table$tooth))]
  expect_identical(kg, c(0L, NA_integer_))
})

test_that("the caries severity scale is reported, because the number alone is not readable", {
  # 0-6 is an ICDAS depth on an unfilled surface and a CARS score on a filled
  # one; the surface's filling state decides which.
  chart <- chart_of(list(`16` = list(
    cariesSeverity = list(occlusal = 4L, buccal = 2L),
    fillingSurfaces = list("buccal"),
    fillingSurfaceMaterials = list(buccal = "composite")
  )))
  table <- odontogram_table(chart, "surface", complete = FALSE)
  scale <- stats::setNames(as.character(table$severity_scale), as.character(table$surface))
  expect_identical(scale[["occlusal"]], "icdas")
  expect_identical(scale[["buccal"]], "cars")
  expect_true(is.na(scale[["mesial"]]))
})

test_that("the gingival measurements have no occlusal site", {
  # There is no occlusal gingiva. Reporting NA there is the difference between
  # "no site" and "a site that measured nothing".
  chart <- chart_of(list(`16` = list(pi = list(buccal = 2L), plaque = list("buccal"))))
  table <- odontogram_table(chart, "surface", complete = FALSE)
  occlusal <- table[table$surface == "occlusal", ]
  expect_true(is.na(occlusal$pi))
  expect_true(is.na(occlusal$plaque))
  expect_true(is.na(occlusal$furcation))
})

test_that("per-surface factor levels come from the schema, not from this package", {
  table <- odontogram_table(chart_of(list()), "surface", complete = FALSE)
  tooth <- spec_json("payload.schema.json")$`$defs`$tooth$properties
  expect_identical(
    levels(table$radiographic_depth),
    unlist(tooth$radiographicDepth$properties$buccal$enum, use.names = FALSE)
  )
  expect_identical(
    levels(table$filling_material),
    unlist(tooth$fillingSurfaceMaterials$properties$buccal$enum, use.names = FALSE)
  )
  expect_identical(
    levels(table$filling_defect),
    unlist(tooth$fillingDefect$properties$buccal$enum, use.names = FALSE)
  )
})

perio_tooth <- function(pd = list(), gm = list(), bop = list(), sup = list()) {
  chart_of(list(`16` = list(perio = list(pd = pd, gm = gm, bop = bop, sup = sup))))
}

test_that("an unprobed site is not a reading of zero", {
  sites <- odontogram_table(perio_tooth(pd = list(MB = 5L), gm = list(MB = 0L)), "site", complete = FALSE)
  row <- function(site) sites[as.character(sites$site) == site, ]
  expect_identical(row("MB")$pd, 5L)
  expect_true(is.na(row("DB")$pd))
  expect_true(is.na(row("DB")$gm))
  expect_true(is.na(row("DB")$cal))
})

test_that("a missing gingival margin defaults to zero only where a depth was taken", {
  # The specification's own rule: "Defaults to 0 for a site that has a `pd` but
  # no `gm`." A site with no depth gets no default -- there is nothing for the
  # margin to be measured against.
  sites <- odontogram_table(perio_tooth(pd = list(MB = 4L), gm = list()), "site", complete = FALSE)
  expect_identical(sites$gm[sites$site == "MB"], 0L)
  expect_true(is.na(sites$gm[sites$site == "B"]))
})

test_that("attachment level follows the margin's published sign convention", {
  # `gm` is signed, recession positive and a coronal margin or pseudopocket
  # negative, so the attachment level is the sum.
  sites <- odontogram_table(
    perio_tooth(pd = list(MB = 5L, B = 4L, DB = 6L), gm = list(MB = 2L, B = -1L, DB = 0L)),
    "site",
    complete = FALSE
  )
  value <- function(column, site) sites[[column]][as.character(sites$site) == site]
  expect_identical(value("cal", "MB"), 7L)
  expect_identical(value("cal", "B"), 3L)
  expect_identical(value("cal", "DB"), 6L)
  # Recession is the margin's apical part only: a pseudopocket is not recession.
  expect_identical(value("recession", "MB"), 2L)
  expect_identical(value("recession", "B"), 0L)
})

test_that("a site cannot bleed if it was not probed", {
  # The specification says a site in `bop` that is not in `pd` is ignored. It
  # becomes NA, not TRUE: the alternative publishes a bleeding score for a site
  # nobody touched.
  sites <- odontogram_table(
    perio_tooth(
      pd = list(MB = 4L, B = 3L), gm = list(MB = 0L),
      bop = list("MB", "DL"), sup = list("MB")
    ),
    "site",
    complete = FALSE
  )
  value <- function(column, site) sites[[column]][as.character(sites$site) == site]
  expect_true(value("bop", "MB"))
  expect_true(value("sup", "MB"))
  # Probed and not bleeding is a reading of FALSE ...
  expect_false(value("bop", "B"))
  expect_false(value("sup", "B"))
  # ... while a site listed as bleeding but never probed is ignored.
  expect_true(is.na(value("bop", "DL")))
})

test_that("sites carry their aspect and whether they are interproximal", {
  sites <- odontogram_table(perio_tooth(), "site", complete = FALSE)
  aspect <- stats::setNames(as.character(sites$aspect), as.character(sites$site))
  expect_identical(unname(aspect[c("MB", "B", "DB")]), rep("buccal", 3L))
  expect_identical(unname(aspect[c("ML", "L", "DL")]), rep("lingual", 3L))
  expect_identical(
    as.character(sites$site[sites$interdental]),
    c("MB", "DB", "ML", "DL")
  )
})

test_that("the plan chart is a separate chart, and asking for an absent one says so", {
  chart <- odontogram_chart(
    list(
      version = "2.22", globals = list(),
      teeth = list(`16` = list(mobility = "m1")),
      plan = list(`16` = list(extractionPlan = TRUE))
    ),
    validate = "error"
  )
  status <- odontogram_table(chart, "tooth", complete = FALSE)
  plan <- odontogram_table(chart, "tooth", which = "plan", complete = FALSE)
  expect_identical(as.character(status$mobility), "m1")
  expect_true(is.na(plan$mobility))
  expect_true(plan$extraction_plan)

  expect_error(
    odontogram_table(chart_of(list()), which = "plan"),
    "carries no treatment-plan chart"
  )
})

test_that("as.data.frame and as_tibble reach the same table", {
  chart <- chart_of(list(`16` = list(mobility = "m1")))
  expect_identical(
    as.data.frame(chart, level = "site", complete = FALSE),
    odontogram_table(chart, "site", complete = FALSE)
  )
  skip_if_not_installed("tibble")
  tbl <- tibble::as_tibble(chart, level = "surface", complete = FALSE)
  expect_s3_class(tbl, "tbl_df")
  expect_identical(
    as.data.frame(tbl),
    odontogram_table(chart, "surface", complete = FALSE)
  )
})

test_that("odontogram_table refuses anything that is not a chart", {
  expect_error(odontogram_table(list()), "expected an `odontogram_chart`")
})
