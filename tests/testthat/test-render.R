# The render contract: reading it, and composing it correctly.
#
# The composition is checked against the engine's own output rather than against
# itself. `render.json` publishes, beside the rules, twenty-six COMPLETE states
# per view with the complete set of elements the engine's renderer made visible
# for each -- charts where findings interact, which is exactly what a rule
# describing one finding cannot tell you. Reproducing all fifty-two from the
# rules alone is the only check here that could fail for an interesting reason.

test_that("it reports what the contract covers", {
  info <- render_info()
  expect_identical(info$view, c("front", "occlusal"))
  expect_true(all(info$rules > 0L))
  expect_true(all(info$contexts == 4L))

  # The rules were derived by rendering a real template, so the template has to
  # be one this package also carries the drawing for.
  expect_true(all(info$probe_template %in% tooth_templates()$template))

  expect_identical(
    render_convention()$spec_version, spec_info()$contract$renderVersion
  )
})

test_that("it states the parts of the convention that cannot be read off the data", {
  convention <- render_convention()
  # Rule ORDER is load-bearing and invisible in the numbers; so is what a rule
  # naming an absent element means. Both are wrong by default if guessed.
  expect_match(convention$order, "PUBLISHED ORDER")
  expect_match(convention$absent, "no-op")
  expect_match(convention$rule, "ancestor")
  expect_match(convention$seed, "NOT a condition")
})

test_that("it composes the published rules into the published vectors", {
  # The whole file in one test. A missing rule, a rule applied in the wrong
  # order, a pattern matched by equality instead of containment, or a severity
  # ramp applied to the wrong element all land here.
  problems <- character()
  for (view in c("front", "occlusal")) {
    for (vector in render_spec()$views[[view]]$vectors) {
      expected <- do.call(rbind, lapply(vector$layers, function(l) {
        data.frame(
          id = json_scalar_chr(l$id),
          opacity = json_scalar_chr(l$opacity),
          class = json_scalar_chr(l$class),
          stringsAsFactors = FALSE
        )
      }))
      expected <- expected[order(expected$id), ]
      got <- tooth_layers(vector$state, view = view)
      got <- got[order(got$id), ]
      rownames(expected) <- NULL
      rownames(got) <- NULL
      if (!identical(got, expected)) {
        missing <- setdiff(expected$id, got$id)
        extra <- setdiff(got$id, expected$id)
        shared <- intersect(got$id, expected$id)
        style <- function(x, ids) paste(x$opacity[match(ids, x$id)], x$class[match(ids, x$id)])
        restyled <- shared[style(got, shared) != style(expected, shared)]
        problems <- c(problems, sprintf(
          "%s/%s: missing %s; unexpected %s; restyled %s",
          view, json_scalar_chr(vector$name),
          if (length(missing)) paste(missing, collapse = ",") else "-",
          if (length(extra)) paste(extra, collapse = ",") else "-",
          if (length(restyled)) paste(restyled, collapse = ",") else "-"
        ))
      }
    }
  }
  # Asserted once, naming every vector that disagreed: a per-vector expectation
  # would stop at the first and hide whether one rule is wrong or twenty.
  expect_identical(problems, character())
})

test_that("an uncharted tooth resolves to a sound tooth, not to nothing", {
  # "Absence is not zero" again, in the drawing: a tooth with no record is a
  # tooth nobody found anything on, and the chart draws it.
  baseline <- tooth_layers(NULL)
  expect_true(nrow(baseline) > 10L)
  expect_true("tooth-base" %in% baseline$id)
  expect_identical(tooth_layers(list()), baseline)

  # ...and explicitly charting the axis's skip value is the same tooth.
  expect_identical(tooth_layers(list(toothSelection = "tooth-base")), baseline)
})

test_that("tooth status selects the baseline the rest of the record is read against", {
  present <- tooth_layers(list(toothSelection = "tooth-base"))
  implant <- tooth_layers(list(toothSelection = "implant"))
  gap <- tooth_layers(list(toothSelection = "none"))
  milk <- tooth_layers(list(toothSelection = "milktooth"))

  expect_true("implant-base" %in% implant$id)
  expect_false("tooth-base" %in% implant$id)
  expect_true("milktooth-base" %in% milk$id)
  expect_false("tooth-base" %in% gap$id)
  expect_false(identical(present$id, implant$id))

  # A peri-implant finding draws on an implant and nowhere else -- the rule is
  # published per context, and reading it from the wrong one would show bone
  # loss around a natural root.
  diseased <- list(toothSelection = "implant", periImplant = "peri-implantitis-severe")
  expect_true("peri-implant-bone-loss" %in% tooth_layers(diseased)$id)
  expect_false("peri-implant-bone-loss" %in%
    tooth_layers(list(toothSelection = "tooth-base", periImplant = "peri-implantitis-severe"))$id)
})

test_that("a rule matches a record carrying more than it asks for", {
  # The published `axes` are a pattern: a rule keyed on one carious surface has
  # to fire on a tooth with three, or a mouth full of caries draws one lesion.
  three <- list(caries = list("caries-occlusal", "caries-mesial", "caries-distal"))
  layers <- tooth_layers(three)$id
  expect_true(all(c("caries-occlusal", "caries-mesial", "caries-distal") %in% layers))

  # The same for an object-valued field.
  two_fillings <- list(
    fillingSurfaces = list("occlusal", "mesial"),
    fillingSurfaceMaterials = list(occlusal = "amalgam", mesial = "composite")
  )
  filled <- tooth_layers(two_fillings)$id
  expect_true(all(c("filling-amalgam-occlusal", "filling-composite-mesial") %in% filled))
})

test_that("a filling on a carious surface replaces the lesion rather than joining it", {
  # The sharp case of rule ORDER. Primary caries and recurrent caries are the
  # same surface in two different states, never both at once -- and the only
  # thing that says so is that the replacing rule is published after the one it
  # replaces.
  carious <- tooth_layers(list(caries = list("caries-occlusal")))$id
  expect_true("caries-occlusal" %in% carious)

  filled <- tooth_layers(list(
    caries = list("caries-occlusal"),
    fillingSurfaces = list("occlusal"),
    fillingSurfaceMaterials = list(occlusal = "gic")
  ))$id
  expect_true("subcaries-occlusal" %in% filled)
  expect_false("caries-occlusal" %in% filled)
})

test_that("severity restyles the lesion it was charted on", {
  deep <- tooth_layers(list(
    caries = list("caries-occlusal"), cariesSeverity = list(occlusal = 6L)
  ))
  shallow <- tooth_layers(list(
    caries = list("caries-occlusal"), cariesSeverity = list(occlusal = 1L)
  ))
  row <- function(x) x[x$id == "caries-occlusal", c("opacity", "class")]
  expect_false(identical(row(deep), row(shallow)))

  # A severity charted on a surface with no lesion changes nothing: the engine
  # keeps the two fields independent and a chart may carry a stale one.
  stale <- tooth_layers(list(cariesSeverity = list(occlusal = 6L)))
  expect_identical(stale, tooth_layers(NULL))

  # A filled surface takes the recurrent ramp, not the primary one.
  recurrent <- tooth_layers(list(
    caries = list("caries-occlusal"), cariesSeverity = list(occlusal = 3L),
    fillingSurfaces = list("occlusal"),
    fillingSurfaceMaterials = list(occlusal = "amalgam")
  ))
  ramp <- render_spec()$severity
  expect_identical(
    recurrent$opacity[recurrent$id == "subcaries-occlusal"],
    json_scalar_chr(ramp$recurrent[["3"]]$opacity)
  )
})

test_that("an endodontic filling suppresses the pulp glyph a diagnosis switched on", {
  # The interaction that a single-axis rule cannot describe, and the reason the
  # published document has a second half at all.
  untreated <- tooth_layers(list(pulpDx = "necrosis"))$id
  expect_true("tooth-inflam-pulp" %in% untreated)

  treated <- tooth_layers(list(pulpDx = "necrosis", endo = "endo-filling"))$id
  expect_false("tooth-inflam-pulp" %in% treated)
  expect_true("endo-filling" %in% treated)
})

test_that("the two views disagree where the drawings do", {
  # A lingual lesion has no element to paint on a buccal aspect; the occlusal
  # drawing is the only one that carries it. Resolving the wrong view would
  # silently drop the finding -- or draw it on a surface that is not there.
  lingual <- list(caries = list("caries-lingual"))
  expect_false("caries-lingual" %in% tooth_layers(lingual, view = "front")$id)
  expect_true("caries-lingual" %in% tooth_layers(lingual, view = "occlusal")$id)
})

test_that("the discoloration tint is published where no layer could carry it", {
  tints <- discoloration_tint()
  expect_true(length(tints) > 0L)
  expect_true(all(grepl("^#|^rgb|^var", tints)))
  expect_identical(discoloration_tint("tetracycline"), unname(tints["tetracycline"]))
  expect_identical(discoloration_tint("not-a-cause"), NA_character_)

  # And it is genuinely absent from the layers: a consumer reading only
  # `tooth_layers()` draws an untinted crown.
  expect_identical(
    tooth_layers(list(discoloration = "tetracycline")), tooth_layers(NULL)
  )
})

test_that("it refuses a tooth status it has no context for", {
  expect_error(
    tooth_layers(list(toothSelection = "pontic")),
    "not a tooth status"
  )
  expect_error(tooth_layers("16"), "must be one tooth's record")
})
