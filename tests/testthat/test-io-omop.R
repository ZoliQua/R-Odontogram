chart_of <- function(teeth, case = NULL) {
  payload <- list(version = "2.22", globals = list(), teeth = teeth)
  if (!is.null(case)) payload$case <- case
  suppressWarnings(odontogram_chart(payload, validate = "none"))
}

one_site <- function(depth, margin = 0L, bleeding = FALSE) {
  perio <- list(pd = list(MB = as.integer(depth)),
                gm = list(MB = as.integer(margin)))
  if (bleeding) perio$bop <- list("MB")
  list(`16` = list(perio = perio))
}

# The CDM v5.4 field lists, copied from OHDSI's own
# inst/csv/OMOP_CDMv5.4_Field_Level.csv. Pinned here as literals so a renamed
# or reordered column fails in this package rather than in someone's database.
MEASUREMENT_FIELDS <- c(
  "measurement_id", "person_id", "measurement_concept_id", "measurement_date",
  "measurement_datetime", "measurement_time", "measurement_type_concept_id",
  "operator_concept_id", "value_as_number", "value_as_concept_id",
  "unit_concept_id", "range_low", "range_high", "provider_id",
  "visit_occurrence_id", "visit_detail_id", "measurement_source_value",
  "measurement_source_concept_id", "unit_source_value",
  "unit_source_concept_id", "value_source_value", "measurement_event_id",
  "meas_event_field_concept_id"
)
PERSON_FIELDS <- c(
  "person_id", "gender_concept_id", "year_of_birth", "month_of_birth",
  "day_of_birth", "birth_datetime", "race_concept_id", "ethnicity_concept_id",
  "location_id", "provider_id", "care_site_id", "person_source_value",
  "gender_source_value", "gender_source_concept_id", "race_source_value",
  "race_source_concept_id", "ethnicity_source_value",
  "ethnicity_source_concept_id"
)

test_that("the tables carry the CDM's columns in the CDM's order", {
  omop <- write_omop(list(a = chart_of(one_site(4))),
                     measurement_date = "2024-05-01")
  expect_identical(names(omop$measurement), MEASUREMENT_FIELDS)
  expect_identical(names(omop$person), PERSON_FIELDS)
})

test_that("an empty cohort still gets the full column set", {
  omop <- write_omop(list(a = chart_of(list(`16` = list()))),
                     measurement_date = "2024-05-01")
  expect_identical(names(omop$measurement), MEASUREMENT_FIELDS)
  expect_identical(nrow(omop$measurement), 0L)
  expect_identical(nrow(omop$person), 1L)
})

test_that("no concept id is ever guessed", {
  omop <- write_omop(list(a = chart_of(one_site(4, 2, TRUE))),
                     measurement_date = "2024-05-01")
  concept_columns <- grep("_concept_id$", names(omop$measurement), value = TRUE)
  for (column in concept_columns) {
    values <- stats::na.omit(omop$measurement[[column]])
    expect_true(all(values == 0L), info = column)
  }
  for (column in grep("_concept_id$", names(omop$person), value = TRUE)) {
    values <- stats::na.omit(omop$person[[column]])
    expect_true(all(values == 0L), info = column)
  }
})

test_that("the tooth and the site survive a model that cannot hold them", {
  omop <- write_omop(list(a = chart_of(one_site(5))),
                     measurement_date = "2024-05-01")
  # Select by source code, not by value: with no recession the depth and the
  # attachment level are the same number, and `== 5` would also pick up the
  # NA-valued bleeding row.
  depth <- omop$measurement[
    grepl("^32910-2", omop$measurement$measurement_source_value),
  ]
  expect_identical(depth$measurement_source_value, "32910-2|16|MB")
  parts <- strsplit(depth$measurement_source_value, "|", fixed = TRUE)[[1L]]
  expect_identical(parts, c("32910-2", "16", "MB"))
  # And relationally, in a frame that is deliberately not a CDM table.
  mapped <- omop$sites[omop$sites$measurement_id == depth$measurement_id, ]
  expect_identical(mapped$tooth, "16")
  expect_identical(mapped$site, "MB")
})

test_that("the chart's own examination date beats the fallback", {
  chart <- chart_of(one_site(4), case = list(examDate = "2019-03-07"))
  omop <- write_omop(list(a = chart), measurement_date = "2024-05-01")
  expect_true(all(omop$measurement$measurement_date == "2019-03-07"))
})

test_that("a chart with no date anywhere is an error, not today", {
  chart <- chart_of(one_site(4))
  expect_error(write_omop(list(a = chart)), "no `case\\$examDate`")
  expect_error(write_omop(list(a = chart)), "not defaulted to today")
  # And no row escapes carrying the date of the export.
  expect_false(any(grepl(format(Sys.Date()), capture.output(
    try(write_omop(list(a = chart)), silent = TRUE)
  ))))
})

test_that("the patient's name is never written anywhere", {
  chart <- chart_of(
    one_site(4),
    case = list(patientName = "Teszt Elek", patientDob = "1972-08-15",
                examDate = "2024-01-02")
  )
  omop <- write_omop(list(`rec-1` = chart))
  flattened <- unlist(lapply(omop, function(table) {
    as.character(unlist(table, use.names = FALSE))
  }))
  expect_false(any(grepl("Teszt", flattened, fixed = TRUE)))
  expect_false(any(grepl("Elek", flattened, fixed = TRUE)))
})

test_that("a date of birth is reduced to the year the CDM asks for", {
  chart <- chart_of(
    one_site(4),
    case = list(patientDob = "1972-08-15", examDate = "2024-01-02")
  )
  person <- write_omop(list(a = chart))$person
  expect_identical(person$year_of_birth, 1972L)
  expect_true(is.na(person$month_of_birth))
  expect_true(is.na(person$day_of_birth))
  expect_true(is.na(person$birth_datetime))
})

test_that("a chart with no date of birth leaves the year missing", {
  chart <- chart_of(one_site(4), case = list(examDate = "2024-01-02"))
  expect_true(is.na(write_omop(list(a = chart))$person$year_of_birth))
})

test_that("bleeding goes to the source value, not to a number", {
  omop <- write_omop(list(a = chart_of(one_site(4, 0L, TRUE))),
                     measurement_date = "2024-05-01")
  bop <- omop$measurement[
    grepl("^perio-bop", omop$measurement$measurement_source_value),
  ]
  expect_identical(nrow(bop), 1L)
  expect_true(is.na(bop$value_as_number))
  expect_identical(bop$value_source_value, "true")
  expect_identical(bop$value_as_concept_id, 0L)
  expect_true(is.na(bop$unit_source_value))
})

test_that("a site that is not bleeding says so rather than saying nothing", {
  omop <- write_omop(list(a = chart_of(one_site(4))),
                     measurement_date = "2024-05-01")
  bop <- omop$measurement[
    grepl("^perio-bop", omop$measurement$measurement_source_value),
  ]
  expect_identical(bop$value_source_value, "false")
})

test_that("recession is written only where there is any", {
  without <- write_omop(list(a = chart_of(one_site(4, 0L))),
                        measurement_date = "2024-05-01")$measurement
  with <- write_omop(list(a = chart_of(one_site(4, 3L))),
                     measurement_date = "2024-05-01")$measurement
  expect_false(any(grepl("^32911-0", without$measurement_source_value)))
  recession <- with[grepl("^32911-0", with$measurement_source_value), ]
  expect_identical(recession$value_as_number, 3)
  # And the attachment level follows pd + gm, as everywhere else.
  cal <- with[grepl("^32912-8", with$measurement_source_value), ]
  expect_identical(cal$value_as_number, 7)
})

test_that("the unmapped list names every source code that needs a vocabulary", {
  omop <- write_omop(list(a = chart_of(one_site(4, 2L, TRUE))),
                     measurement_date = "2024-05-01")
  expect_setequal(omop$unmapped$source_value,
                  c("32910-2", "32911-0", "32912-8", "perio-bop"))
  expect_identical(sum(omop$unmapped$rows), nrow(omop$measurement))
})

test_that("person ids are sequential and the source key is kept", {
  charts <- list(`rec-9` = chart_of(one_site(4)),
                 `rec-3` = chart_of(one_site(6)))
  omop <- write_omop(charts, measurement_date = "2024-05-01")
  expect_identical(omop$person$person_id, 1:2)
  expect_identical(omop$person$person_source_value, c("rec-9", "rec-3"))
  expect_setequal(unique(omop$measurement$person_id), 1:2)
})

test_that("writing to a directory produces both tables with the CDM headers", {
  dir <- withr::local_tempdir()
  write_omop(list(a = chart_of(one_site(4))), dir = dir,
             measurement_date = "2024-05-01")
  expect_setequal(list.files(dir), c("person.csv", "measurement.csv"))
  written <- utils::read.csv(file.path(dir, "measurement.csv"))
  expect_identical(names(written), MEASUREMENT_FIELDS)
  expect_identical(
    names(utils::read.csv(file.path(dir, "person.csv"))), PERSON_FIELDS
  )
})

test_that("write_omop() refuses a cohort it cannot key", {
  chart <- chart_of(one_site(4), case = list(examDate = "2024-01-02"))
  expect_error(write_omop(list(chart)), "must be named")
  expect_error(write_omop(stats::setNames(list(chart), "")), "must be named")
  expect_error(write_omop(list()), "non-empty list")
  expect_error(write_omop(list(a = "not a chart")), "non-empty list")
  expect_error(write_omop(list(a = chart), measurement_date = "01/02/2024"),
               "ISO date")
})
