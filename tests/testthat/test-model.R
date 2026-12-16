two_patients <- list(
  p1 = read_odontogram(
    '{"version":"2.22","globals":{},"teeth":{
       "16":{"mobility":"m2","perio":{"pd":{"MB":6,"B":5},"bop":["MB"]}},
       "26":{"mobility":"m1"}}}'
  ),
  p2 = read_odontogram(
    '{"version":"2.22","globals":{},"teeth":{
       "16":{"mobility":"none","perio":{"pd":{"MB":3,"B":2},"bop":[]}}}}'
  )
)

test_that("the subject is the cluster, and it has to be named", {
  expect_error(
    odontogram_model(unname(two_patients), "mobility"),
    "must be named with one distinct subject identifier"
  )
  spec <- odontogram_model(two_patients, "mobility")
  expect_equal(spec$cluster, "subject")
  expect_equal(spec$subjects, c("p1", "p2"))
  expect_true("subject" %in% names(spec$data))
  expect_equal(levels(spec$data$subject), c("p1", "p2"))
})

test_that("a tooth charted at the skip value is an observation, not a gap", {
  # p2's single tooth is written `mobility: none`. The examiner looked and
  # found nothing; dropping it would model only the damaged teeth and would
  # leave p2 contributing nothing at all.
  spec <- odontogram_model(two_patients, "mobility")
  expect_equal(spec$observations, 3L)
  expect_equal(unname(spec$observations_per_subject[["p2"]]), 1L)
  expect_equal(as.character(spec$data$mobility[spec$data$subject == "p2"]), "none")
})

test_that("a GEE clusters on the mouth and a mixed model nests inside it", {
  gee <- odontogram_model(two_patients, "mobility", approach = "gee")
  expect_equal(deparse(gee$formula), "mobility ~ 1")
  expect_match(gee$call_text, "geepack::geeglm")
  expect_match(gee$call_text, "id = subject")
  expect_match(gee$call_text, 'corstr = "exchangeable"')

  mixed <- odontogram_model(two_patients, "mobility", approach = "mixed")
  expect_equal(deparse(mixed$formula), "mobility ~ 1 + (1 | subject)")
  expect_false(mixed$nests_teeth)
})

test_that("below tooth level a mixed model nests teeth inside mouths as well", {
  sites <- odontogram_model(two_patients, "pd", level = "site",
                            approach = "mixed", family = "gaussian")
  expect_true(sites$nests_teeth)
  expect_equal(deparse(sites$formula), "pd ~ 1 + (1 | subject/tooth)")
  expect_equal(sites$observations, 4L)

  # A GEE needs no second level: the mouth absorbs correlation at every level
  # inside it.
  gee <- odontogram_model(two_patients, "pd", level = "site",
                          approach = "gee", family = "gaussian")
  expect_equal(deparse(gee$formula), "pd ~ 1")
  expect_match(gee$call_text, "id = subject")
})

test_that("a gaussian mixed model is lmer, not glmer with a family", {
  # `glmer(family = gaussian)` is the deprecated shortcut and warns.
  gaussian <- odontogram_model(two_patients, "pd", level = "site",
                               approach = "mixed", family = "gaussian")
  expect_match(gaussian$call_text, "lme4::lmer\\(")
  expect_false(grepl("family", gaussian$call_text))

  binomial <- odontogram_model(two_patients, "bop", level = "site",
                               approach = "mixed", family = "binomial")
  expect_match(binomial$call_text, "lme4::glmer\\(")
  expect_match(binomial$call_text, "family = binomial")
})

test_that("a group becomes the predictor and has to cover every subject", {
  spec <- odontogram_model(two_patients, "mobility",
                           groups = c(p1 = "test", p2 = "control"))
  expect_equal(deparse(spec$formula), "mobility ~ group")
  expect_true(is.factor(spec$data$group))
  expect_equal(
    as.character(spec$data$group[spec$data$subject == "p1"]),
    rep("test", 2L)
  )

  expect_error(
    odontogram_model(two_patients, "mobility", groups = c("test", "control")),
    "must be named by subject"
  )
  expect_error(
    odontogram_model(two_patients, "mobility", groups = c(p1 = "test")),
    "no group for p2"
  )
  expect_error(
    odontogram_model(two_patients, "mobility",
                     groups = c(p1 = "test", p2 = "test")),
    "only one group"
  )
})

test_that("an outcome that is not a column of that level says which are", {
  expect_error(
    odontogram_model(two_patients, "pd", level = "tooth"),
    "is not a column of"
  )
  expect_error(
    odontogram_model(two_patients, "nonsense"),
    "Its columns are"
  )
})

test_that("nothing charted is refused rather than modelled", {
  empty <- list(
    a = read_odontogram('{"version":"2.22","globals":{},"teeth":{}}'),
    b = read_odontogram('{"version":"2.22","globals":{},"teeth":{}}')
  )
  expect_error(
    odontogram_model(empty, "mobility"),
    "nothing to model"
  )
  expect_error(odontogram_model(list(), "mobility"), "non-empty list")
  expect_error(
    odontogram_model(list(a = two_patients$p1, b = "not a chart"), "mobility"),
    "is not an `odontogram_chart`"
  )
})

test_that("fitting without the suggested package says what to install and what to do instead", {
  # These packages are Suggests: building the frame and the formula must never
  # need them, and asking to fit must fail with somewhere to go.
  skip_if(requireNamespace("geepack", quietly = TRUE), "geepack is installed")
  expect_error(
    odontogram_model(two_patients, "mobility", fit = TRUE),
    "install.packages\\(\"geepack\"\\)"
  )
})

test_that("building the ingredients never needs the fitting package", {
  spec <- odontogram_model(two_patients, "mobility", approach = "mixed")
  expect_null(spec$fit)
  expect_s3_class(spec$formula, "formula")
  expect_s3_class(spec$data, "data.frame")
})
