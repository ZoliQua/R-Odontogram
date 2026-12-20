chart_of <- function(teeth, case = NULL) {
  payload <- list(version = "2.22", globals = list(), teeth = teeth)
  if (!is.null(case)) payload$case <- case
  suppressWarnings(odontogram_chart(payload, validate = "none"))
}

record <- function() read_odontogram(system.file(
  "extdata", "periodontal-record.json", package = "odontogram"
))

# The seventeen dictionary columns of a verified REDCap export, pinned as
# literals: a renamed or reordered column makes the import fail at the far end,
# where it is much harder to diagnose.
DICTIONARY_COLUMNS <- c(
  "Variable / Field Name", "Form Name", "Section Header", "Field Type",
  "Field Label", "Choices, Calculations, OR Slider Labels", "Field Note",
  "Text Validation Type OR Show Slider Number", "Text Validation Min",
  "Text Validation Max", "Identifier?",
  "Branching Logic (Show field only if...)", "Required Field?",
  "Custom Alignment", "Question Number (surveys only)", "Matrix Group Name",
  "Matrix Ranking?"
)

test_that("the dictionary carries REDCap's columns in REDCap's order", {
  expect_identical(names(redcap_dictionary()), DICTIONARY_COLUMNS)
})

test_that("extra columns are appended for instances that want them", {
  dictionary <- redcap_dictionary(extra_columns = "Field Annotation")
  expect_identical(names(dictionary), c(DICTIONARY_COLUMNS, "Field Annotation"))
  expect_true(all(dictionary[["Field Annotation"]] == ""))
})

test_that("no field is marked as identifying, because none identifies anyone", {
  dictionary <- redcap_dictionary()
  expect_true(all(dictionary[["Identifier?"]] == ""))
  expect_true(all(dictionary[["Required Field?"]] == ""))
})

test_that("the dictionary describes exactly the columns the data has", {
  export <- write_redcap(list(a = record()))
  expect_identical(
    dictionary_names <- export$dictionary[["Variable / Field Name"]],
    names(export$data)
  )
  expect_identical(dictionary_names[1L], "record_id")
})

test_that("the instrument name reaches every row of the dictionary", {
  dictionary <- redcap_dictionary(form = "perio_visit")
  expect_true(all(dictionary[["Form Name"]] == "perio_visit"))
})

test_that("the record id is the name the caller gave the chart", {
  charts <- list(`rec-9` = record(), `rec-3` = record())
  export <- write_redcap(charts)
  expect_identical(export$data$record_id, c("rec-9", "rec-3"))
  expect_identical(nrow(export$data), 2L)
})

test_that("the indices land in the right columns", {
  # The restored mouth, not the periodontal one: there D, M, F and DMFT are
  # 3, 4, 9 and 16, so a column that read the wrong component of the same
  # vector cannot hide behind four zeros.
  chart <- read_odontogram(system.file(
    "extdata", "restored-mouth.json", package = "odontogram"
  ))
  export <- write_redcap(list(a = chart))
  expect_identical(export$data$dmft_total, as.character(dmft(chart)[["DMFT"]]))
  expect_identical(export$data$dmft_d, as.character(dmft(chart)[["D"]]))
  expect_identical(export$data$dmft_m, as.character(dmft(chart)[["M"]]))
  expect_identical(export$data$dmft_f, as.character(dmft(chart)[["F"]]))
  expect_false(identical(export$data$dmft_total, export$data$dmft_d))
})

test_that("the periodontal columns land in the right columns", {
  export <- write_redcap(list(a = record()))
  chart <- record()
  expect_identical(export$data$perio_stage, perio_classification(chart)$stage)
  expect_identical(
    export$data$bop_percent, as.character(bop_percent(chart)[["bop_percent"]])
  )
  expect_identical(
    export$data$esi_severity,
    as.character(extent_severity_index(chart)[["severity"]])
  )
  expect_identical(export$data$eichner_class, eichner_index(chart)$class)
})

test_that("an index that cannot be computed is empty, never zero", {
  # No probing anywhere: there is no bleeding percentage and no extent score.
  chart <- chart_of(list(`16` = list(toothSelection = "tooth-base")))
  export <- write_redcap(list(a = chart))
  expect_true(is.na(export$data$bop_percent))
  expect_true(is.na(export$data$esi_extent))
  expect_true(is.na(export$data$esi_severity))
  expect_false(any(export$data$bop_percent == "0", na.rm = TRUE))
})

test_that("no cell ever carries the word NaN", {
  # A CSV cell reading "NaN" is text REDCap would store, not a missing value
  # it would skip. Every cell must be a real value or empty.
  charts <- list(
    a = record(),
    b = chart_of(list(`16` = list(toothSelection = "tooth-base")))
  )
  cells <- as.character(unlist(write_redcap(charts)$data, use.names = FALSE))
  expect_false(any(cells %in% c("NaN", "NA", "Inf", "-Inf"), na.rm = TRUE))
})

test_that("nothing is rounded on the way out", {
  # 32 of 36 sites is 88.888..., and the export says so rather than 88.89.
  export <- write_redcap(list(a = record()))
  expect_identical(
    export$data$esi_extent,
    as.character(extent_severity_index(record())[["extent"]])
  )
  expect_true(grepl("^88\\.8888", export$data$esi_extent))
})

test_that("the patient's name and date of birth are never written", {
  chart <- chart_of(
    list(`16` = list(perio = list(pd = list(MB = 4L)))),
    case = list(patientName = "Teszt Elek", patientDob = "1972-08-15")
  )
  export <- write_redcap(list(`rec-1` = chart))
  flattened <- as.character(unlist(export, use.names = FALSE))
  expect_false(any(grepl("Teszt", flattened, fixed = TRUE)))
  expect_false(any(grepl("1972", flattened, fixed = TRUE)))
})

test_that("writing to a directory produces both files with the right headers", {
  dir <- withr::local_tempdir()
  write_redcap(list(a = record()), dir = dir)
  expect_setequal(
    list.files(dir), c("odontogram_data.csv", "odontogram_dictionary.csv")
  )
  dictionary <- utils::read.csv(
    file.path(dir, "odontogram_dictionary.csv"), check.names = FALSE
  )
  expect_identical(names(dictionary), DICTIONARY_COLUMNS)
  expect_identical(nrow(dictionary), nrow(redcap_dictionary()))
})

test_that("the written data CSV has the dictionary's variables as columns", {
  dir <- withr::local_tempdir()
  export <- write_redcap(list(a = record()), dir = dir)
  data <- utils::read.csv(file.path(dir, "odontogram_data.csv"),
                          check.names = FALSE)
  expect_identical(names(data), export$dictionary[["Variable / Field Name"]])
})

test_that("write_redcap() refuses a cohort it cannot key", {
  expect_error(write_redcap(list(record())), "must be named")
  expect_error(write_redcap(stats::setNames(list(record()), "")), "must be named")
  expect_error(write_redcap(list()), "non-empty list")
  expect_error(write_redcap(list(a = "not a chart")), "non-empty list")
})

test_that("redcap_dictionary() refuses bad arguments", {
  expect_error(redcap_dictionary(form = ""), "non-empty instrument name")
  expect_error(redcap_dictionary(form = c("a", "b")), "non-empty instrument name")
  expect_error(redcap_dictionary(extra_columns = 1), "character vector")
})
