# odontogram 0.0.0.9000

First development version. Nothing is released yet and no function is stable.

* `cohort_prevalence()` now reports an **exact (Clopper-Pearson) interval**
  around each position's prevalence. Within a tooth position every patient
  contributes exactly one observation, so a binomial interval is exactly right
  there -- but the usual Wald approximation has **zero width** at `p = 0`, and a
  position nobody had decay on is the commonest single result in a caries
  survey. It would report a prevalence of 0 with no uncertainty from forty
  patients; the exact interval gives 0 to 0.088.
* `dmft_distribution()` reports the shape of a population's caries experience:
  the distribution itself, the mean with its interval, the variance-to-mean
  ratio, the observed zeros against the number a Poisson of the same mean
  implies, and van den Broek's (1995) score test.
* That test is **not named for zero inflation, because it does not test for
  it.** On purely overdispersed counts with no structural zeros at all -- a
  negative binomial -- it rejects essentially always, since a long tail
  produces excess zeros by itself; the package's own tests demonstrate this.
  Read a rejection as "a Poisson does not describe this" and use `dispersion`
  to choose: near 1 with excess zeros is a genuine caries-free subpopulation
  and wants a zero-inflated model, well above 1 wants a negative binomial
  first.
* `odontogram_model()` builds the data frame and the formula for comparing
  groups below mouth level, with the clustering already in it. One mouth gives
  up to 192 probing sites and they agree with each other, so counting them as
  192 independent observations multiplies the effective sample size by the
  sites per mouth and shrinks every standard error accordingly -- the commonest
  statistical error in the dental literature. A GEE clusters on the mouth; a
  mixed model nests teeth inside it below tooth level. `lme4` and `geepack` are
  `Suggests`: the frame and the formula are built without either, and
  `call_text` is the exact call to run.
* **Examiner calibration**, which WHO survey methodology requires before a
  survey and repeats during it. `cohen_kappa()` and `weighted_kappa()` for two
  examiners, `fleiss_kappa()` for more, `icc()` for a measurement in
  millimetres in all six Shrout & Fleiss forms, and `bland_altman()` for the
  limits of agreement. `DESCRIPTION` has promised these since the first commit
  and they were not there.
* `weighted_kappa()` **will not guess which axes are graded**, and takes the
  ordered scale as an argument with no default. `axes.json` publishes each
  axis's values in a fixed order, but that is the engine's presentation order
  and it exists just as much for `restorationMaterial`, which is nominal, as
  for `mobility`, which is graded; nothing in the contract separates them.
  Weighting a nominal axis by its list position turns a vocabulary into a
  ruler. `calibrate_examiners()` enforces the same refusal rather than quietly
  passing the presentation order down.
* `calibrate_examiners()` pairs examiners' charts tooth by tooth, and reads
  from the contract what an empty field means. On an axis that always applies,
  silence is the published `skipValue` -- `mobility` absent is `none` -- so the
  teeth both examiners found healthy are counted. On one of the eighteen
  **gated** axes the contract says absence may mean "not charted" or "did not
  apply" and refuses to distinguish them, so a tooth NO examiner charted is
  dropped and counted in `dropped`, while a tooth somebody charted is scored
  for everyone -- one examiner finding calculus where another found none is a
  real disagreement, not a missing observation. Reading those silences as
  agreement instead turns no evidence of agreement into kappa 0.72 on the
  package's own test data.
* `plot_chart()` draws a charted mouth as a clinical odontogram: the engine's
  own measured anatomy, every finding the chart carries, both arches, from the
  patient's right. `odontogram_grob()` returns the same drawing as a grob, one
  `gTree` per tooth and one grob per shape, named after the published element
  so a particular finding can be found and restyled. Nothing about it is this
  package's invention — the outlines, the placement, the visibility rules and
  the colours are all read from the vendored contract, so the R chart and the
  chart the engine draws on screen are the same chart rather than two drawings
  of the same idea.
* An **uncharted tooth is drawn, as a sound tooth**. A chart records findings;
  leaving out the teeth nobody wrote anything about would turn an unexamined
  mouth into a toothless one.
* `plot_chart(side = "both")` draws the status and the plan together, labelled,
  for comparison. Stacked rather than literally side by side: a chart is four
  times wider than it is tall, so a horizontal pair is a strip no device shows
  legibly.
* A **finding this view cannot draw is reported, not dropped**. The render
  contract publishes a rule for such a finding with an empty effect — the view
  stating that it has no drawing for it — which is how `caries-lingual` and the
  four lingual filling materials behave on the lateral view, the lingual
  surface being behind the tooth there. Every one is named when the chart is
  drawn, with the other view offered where it would actually show it, and the
  grob carries the list as `unshown`. A chart that drew a lesion nowhere and
  said nothing would disagree with its own data.
* `plot_perio()` draws the periodontal record the way a perio chart is read:
  per arch, the buccal aspect above and the lingual below, teeth in silhouette,
  the CEJ line, a numbered millimetre grid running apically from it, and the
  gingival margin and pocket-base curves with the attachment loss shaded
  between them. A site nobody probed leaves a GAP — absence is "not charted",
  never "measured zero", and a curve drawn through the gap would invent a
  healthy site at every tooth the examiner skipped.
* Both of an arch's tooth drawings **face the central index band** — crowns
  inward, roots outward into the grid their own measurements are read against —
  and they do so identically in the maxilla and the mandible. The orientation
  follows the aspect, not the arch. Nothing publishes this: the artwork's
  natural placement is crown-down above and crown-up below, so two of the four
  bands are turned over about the CEJ to reach it. The other way up, the
  pockets are measured into the crown — a plausible-looking chart of an
  impossible mouth, which no test of band order or curve values catches, so
  three now pin it.
* Between an arch's two aspects sits the **central index band**: the tooth
  numbers, and the indices that score a tooth rather than one side of it —
  the O'Leary plaque record, Silness-Löe PI, Löe-Silness GI, and the Mombelli
  peri-implant pair mPI and mBI, gated to an arch with an implant exactly as
  the engine gates them. Each is an anatomical tile per tooth, mesial always
  pointing at the midline. An index nobody charted gets no row: an empty row
  would read as "every tooth scored zero", and a grade of zero is never
  stored, because it cannot be told from a surface nobody looked at.
* The periodontal grid is scaled to the teeth and says so. The reference
  anatomy is published without a millimetre scale, so the drawing makes no
  claim to be life-size: the numbers are the measurement and the teeth are a
  backdrop.
* `plot_cohort()` and `cohort_prevalence()` put a population on the arch:
  how often each tooth position met a condition, over the charts in which it
  was at risk of meeting it. A measure returns `NA` for a tooth that was not at
  risk, which keeps it out of both sides of the fraction, and a position nobody
  put at risk is drawn in its own colour rather than at the pale end of the
  ramp — "nobody had caries here" and "nobody had a tooth here" are different
  findings.
* `geom_odontogram()` and `coord_odontogram()` make the same arches available
  in a ggplot, mapping one data row per tooth with `fill` on an ordinary scale.
  `ggplot2` is suggested, not required; every chart this package draws is drawn
  with `grid` and no system dependency at all.
* `odontogram_tokens()` publishes the artwork's own themable colours, read back
  out of the vendored drawings, and `plot_chart(tokens = )` re-colours a chart
  with them. `perio_colours()` does the same for the periodontal chart's own
  colours, which are this package's drawing and not the engine's.
* `tooth_layers()`, `render_convention()` and `render_info()` read the new
  `spec/render.json`: which parts of a drawing each finding shows. It closes the
  eighth and last contract gap — `axes.json` carried an `svgLayer` for only 21
  of 39 activations, and restorations, fillings, substrates, pulp glyphs and
  the per-surface markers were decided in engine code by naming conventions
  written down nowhere. It is derived by running the engine's own renderer, and
  its published rules are held to its published vectors on both sides.

* `tooth_placements()` and `anatomy_transform()` say which drawing goes where:
  the template that draws each FDI tooth and how it has to be turned, over four
  published views. With the geometry, that is everything a chart needs.
* The map could not be read from the published contract before. The engine
  draws one side of the mouth and mirrors the other, so thirty-two positions
  are served by sixteen templates, and nothing in a drawing, a file name or an
  axis said which. It is now published as `spec/anatomy.json` by engine
  `51064c0`, generated from the profile that renders it, and the spec is
  re-vendored from that release.
* The transform convention is published in words beside the data and is read
  rather than assumed: both operations are taken about the TEMPLATE'S viewBox
  centre and not its bounding box, `rotate` comes before `mirror`, and `mirror`
  is a left-right reflection. Each is a coin flip an implementation would have
  had to guess, and the wrong guess draws a plausible tooth in the wrong place.

* The reference tooth anatomy is vendored: 40 measured tooth drawings as
  flattened polygon rings, read with `tooth_templates()`, `tooth_geometry()`
  and `geometry_info()`. A shape's rings arrive as `x`/`y` matrices, ready for
  `grid::polygonGrob()` and needing no SVG renderer and no system dependency.
* It is the one part of the published release this package does not ship
  verbatim. The 41 JSON files are 8.3 MiB; `tools/vendor-spec.R` now verifies
  each against the release manifest, parses it once, and writes a single
  xz-compressed `geometry.rds` of 1.0 MiB. Nothing is renamed, reordered or
  dropped on the way, so the object can be read against the published JSON by
  eye.
* `VENDORED.json` gained a `derived` section recording the digest of every file
  the object was built from, so the derivation is auditable against the
  published release rather than taken on trust. `verify_spec()` checks the
  derived file is still the bytes the vendor script wrote, and `spec_file()`
  now distinguishes three cases that used to collapse into two: a path dropped
  on purpose, a path vendored into a derived file, and a path that does not
  exist.
* The conversion is tested against the PUBLISHER's own tally rather than
  against itself: the engine recorded a layer, shape, ring and point count per
  template when it generated the JSON, and all four are asserted for all 40.
  Dropping a single point from one ring fails it.
* Every `svgLayer` the axis spec names is asserted to exist in the published
  anatomy — the drawing instructions and the drawing cannot disagree without a
  test failing.

* Seventeen published dental indices, each implemented from its source
  publication with a cited help page: `dmft()` and `dmfs()`, `sic_index()`,
  `care_index()`, `treatment_need()`, `icdas_distribution()`,
  `root_caries_index()`, `bop_percent()`, `cdc_aap_case()`,
  `plaque_control_record()`, `plaque_index()`, `gingival_index()`,
  `peri_implant_indices()`, `furcation_involvement()`, `recession_classes()`,
  `peri_implant_status()` and `tooth_wear_distribution()` — alongside the 2017
  classification `perio_classification()` already provides.
* Every one of them reports `NA` rather than 0 for a mouth with nothing
  assessable. A DMFT of 0 is the clinical claim "caries-free", and an
  unexamined mouth has made no such claim; that substitution is the standard
  silent failure of index code and it is tested for in each index.
* Where a definition asks something the chart cannot answer, the function says
  so instead of substituting something close. `dmft()`'s M is *missing due to
  caries* and a chart never records why a tooth is gone, so the assumption is
  an argument and is reported in the result. `recession_classes()` derives the
  Cairo type but READS the Miller class, which needs the mucogingival junction
  and interdental bone. `peri_implant_status()` reads the 2018 status rather
  than deriving it, which would need a radiographic baseline no chart holds.
  `root_caries_index()` states that its numerator is a lower bound.
  `tooth_wear_distribution()` counts causes and does not approximate a BEWE or
  a Smith & Knight grade from them.

* Repository set up: licence, contributor documents, the `R CMD check` workflow,
  and the implementation plan under `design/`.
* The clinical specification published by the React Advanced Odontogram engine
  is vendored under `inst/spec/`, pinned to engine 2.9.1 (payload 2.22, axis
  spec 1.0.0): the axis vocabulary, the payload JSON Schema, the 2017
  periodontal classification vectors, the HL7 FHIR terminology and the two
  conformance goldens.
* `spec_info()`, `spec_file()`, `spec_json()` and `verify_spec()` read and
  verify that vendored copy. `verify_spec()` checks every file against the
  digests the engine published and requires every published file to be either
  vendored or recorded as a deliberate omission, so a hand-edited value set or a
  file lost in packaging fails a test by name.
* `read_fhir()` reads the periodontal half of a bundle too: the LOINC 74029-0
  panel Observation per tooth — six probing sites, furcation, the O'Leary plaque
  record, the Silness-Löe and Löe-Silness indices, keratinized gingiva and the
  two Mombelli peri-implant indices — and the three patient-level evidence
  Observations into the case block. The gingival margin is reconstructed from
  CAL rather than from the recession component, so a pseudopocket survives; a
  reconstructed 0 is left absent rather than written back as a measured zero.
  HbA1c reported in IFCC mmol/mol is converted to NGSP percent, and a unit the
  package cannot interpret is refused rather than guessed at.
* Three periodontal asymmetries are now tested rather than merely documented:
  suppuration is exported nowhere and cannot come back; of the seven case fields
  only the four with evidence Observations do; and the plan chart does not come
  back at all.
* The spec is re-vendored from engine commit `ddac897`, which adds three
  conformance fixtures covering the periodontal record, the case block and the
  plan — the three largest parts of the contract that had no published fixture.
  Their first run found a defect in the published payload schema, now corrected
  upstream: a periodontal record was required to carry all four site maps, which
  the engine's own round-trip output does not. The test here that asserted the
  same thing had encoded that defect as truth.

* `tools/vendor-spec.R` is the only thing that writes `inst/spec/`. The tooth
  geometry and the FHIR package's hidden content index are recorded there as
  deliberate omissions, with reasons.
* `odontogram_axes()`, `axis_values()`, `axis_labels()` and `axis_factor()`
  publish the clinical vocabulary as data, read from the vendored `axes.json`
  rather than retyped into R. `axis_factor()` levels a charted axis in the
  specification's own order -- the clinical order, not the alphabetical one --
  maps the axis's "nothing charted" value to `NA` unless asked to keep it, and
  refuses a value the specification does not declare instead of letting a typo
  become a silent `NA`. A conformance test proves the vocabulary `axes.json`
  declares is exactly what `payload.schema.json` permits on the same field, in
  the same order, since the two files are generated by different generators from
  one registry.
* `validate_payload()` checks a parsed chart document against the vendored
  `payload.schema.json` and reports every disagreement with its JSON Pointer,
  rather than stopping at the first. The validator is written in R against the
  closed keyword subset the schema actually uses, so the package needs no
  JavaScript engine; a test asserts the vendored schema stays inside that
  subset, which is what stops a future spec release from being validated more
  loosely than it reads. Remember that the schema is a *producer* contract: the
  engine's importer is deliberately more tolerant, so a document that fails here
  is one the engine did not write, not necessarily one it cannot read.
* `read_odontogram()` and `write_odontogram()` read and write the engine's own
  chart document, and `odontogram_chart()` wraps a parsed one. What was read is
  what is written: nothing is renamed, defaulted, coerced or filled in, because
  an absent axis means *not charted* and writing a value for it would be
  inventing a clinical finding. All four of the engine's roundtrip goldens
  survive a read and a write unchanged, which is the conformance test for this.
* A chart records what it could not take at face value. Tooth keys outside the
  FDI permanent range are removed, as the specification requires a reader to do,
  and kept in `chart_dropped()`; schema disagreements warn by default and stay
  available from `chart_problems()`. `validate = "error"` refuses a document
  outright and `validate = "none"` skips the check.
* A payload 1.x document is refused, with the reason and where to convert it.
  The 1.4 -> 2.x migration lives in the engine's importer, is not part of the
  published specification and has no conformance vectors, so implementing it
  here would mean reimplementing unpublished behaviour from guesswork -- which
  is the divergence the vendored contract exists to prevent.
* `odontogram_table()` gives a chart as a rectangle at one of the three levels
  an examination is recorded at -- per tooth, per surface, per periodontal site
  -- with `as.data.frame()` and `as_tibble()` methods over it. Site level is the
  one a tooth-level table cannot express at all. Column names are the payload's
  own field names in snake case by one mechanical rule, so every column traces
  back to the field it came from and a field added to a future spec release
  arrives with a name instead of needing one invented for it.
* The `NA` policy is the specification's and is enforced by test: an unprobed
  site is not a depth of 0, an uncharted boolean axis is `NA` and never `FALSE`,
  a present set is exhaustive while an absent one says nothing, a site listed as
  bleeding but never probed is ignored, and `keratinized_gingiva` keeps a
  measured 0 because there it is a reading. A missing gingival margin defaults
  to 0 only where a depth was taken.
* Two things the tables carry that the document leaves implicit, both read from
  the contract rather than assumed: `severity_scale` says whether a 0-6 caries
  severity is an ICDAS depth or a CARS score, which the surface's filling state
  decides and the number alone cannot tell you; and `cal` and `recession` follow
  the gingival margin's published sign convention, recession positive.
* `read_fhir()` reads a HL7 FHIR R4 bundle -- from a file, a JSON string or an
  already-parsed list, which is what a FHIR client hands you -- and rebuilds it
  into a chart. What maps to what is read from the vendored axis registry, which
  publishes the finding code each axis exports under and the value codes it
  carries, so the mapping is a lookup rather than a table maintained here.
  Derived Conditions are ignored, as the engine's own importer ignores them: a
  diagnosis read back as a finding is a finding nobody charted. A finding code
  the specification does not declare is reported, not dropped quietly.
* All four published FHIR bundles rebuild into exactly the documents the
  engine's own importer produced from them -- same fields, same values, same key
  order. That pairing between the two golden files is asserted rather than
  assumed.
* Reading a bundle uncovered a rule that is in neither the schema nor the spec
  bundle's README: the exporter renumbers a tooth charted as primary to its ISO
  3950 primary number, so tooth 14 charted as `milktooth` leaves as body site
  54, while the payload keys every tooth under its permanent slot. A valid
  primary number is therefore mapped back and anything else is passed through to
  be dropped, never renumbered into a tooth it is not.
* `.gitattributes` pins `inst/spec/**` to `-text`, so git never converts the
  line endings of bytes that are digested. Without it the integrity check fails
  on any platform that checks out CRLF.
* The author metadata matches the form the maintainer's CRAN packages use: a
  single `aut`/`cre` person with an ORCID, and `Language: en-US` declared so
  `R CMD check`'s spell check knows which dictionary to use.
* The spec is re-vendored from engine commit `c6e7b12`, which closes five gaps
  that would each have forced this package to retype or guess at a clinical
  fact: the golden bundles now publish the PAYLOAD beside each bundle, so a
  fixture holds a writer to account and not only a reader; `dx-diagnoses.json`
  is new and publishes the per-tooth diagnosis catalog, the one WHO caries
  refinement, the case-level condition catalog and 57 derivation vectors; the
  periodontal vectors gained the payload-to-derivation-input reduction, so an
  implementation can no longer stage the wrong mouth while getting every
  threshold right; and `axes.json` publishes the complete value-group map,
  without which a coding belonging to several groups cannot be resolved to the
  right display.
* A chart now holds its teeth in the engine's own key order -- ascending numeric
  tooth number -- rather than being re-sorted into anatomical arch order. The
  order is not a choice: the engine's charts are JavaScript objects keyed by
  tooth number, and an integer-like object key is iterated in ascending numeric
  order whatever order it was inserted in, so every document the engine writes
  and every payload its FHIR importer rebuilds is in that order. Applying it
  once on the way in is what lets a document read and written back come out the
  same, and what will let `write_fhir()` reproduce a bundle it has just read.
  Anatomical order is a presentation concern and stays one: `tooth` in
  `odontogram_table()` is a factor whose levels run along the arch, so ordering
  a frame by it sorts anatomically.
* `odontogram_diagnoses()` derives the coded dental diagnoses a chart implies,
  one row per tooth per diagnosis, with the WHO ICD-10 code refined by the
  caries depth where the specification publishes a refinement.
  `odontogram_diagnosis_codes()` returns the catalog behind it, read from the
  vendored specification rather than retyped. The derivation RULES are
  reimplemented here, because they are not a table -- they have an ordering, an
  override that replaces a code rather than adding one, a three-way OR, and a
  presence gate that applies to some findings and not others -- and they are
  held to all 57 vectors the specification publishes, plus the diagnoses the
  engine coded into the seven golden bundles.
* Two of the diagnoses have no ICD-10 code at all: peri-implant mucositis and
  peri-implantitis are not in ICD-10. They are derived and reported with an `NA`
  code, which is the honest reading of "the disease exists and the
  classification does not", and a FHIR export emits no `Condition` for them.
* A caries row's depth is `NA` when the chart holds no depth evidence, which
  includes the case where the only severity score sits on a FILLED surface:
  there the number is a CARS activity grade, not an ICDAS depth, and reading it
  as one would report "caries of dentine" from a number that never spoke about
  depth. A radiograph is read either way.
* Externally-supplied data -- a spec document, a tooth record -- is now read
  with exact matching throughout. `$` on a list falls back to PARTIAL matching
  when there is no exact match, so `entry$icd10` returned `icd10Display` on the
  two entries that have no ICD-10 code, and `record$caries` returns
  `cariesSeverity` on a record that has a severity score but no charted surface.
  Both were live cases, and both now have a regression test.
* `perio_classification()` derives the 2017 World Workshop periodontal
  classification -- diagnosis, stage, grade and extent -- from a chart, and
  applies any per-axis override the clinician pinned. It reports which axes were
  overridden, the derived values underneath, and the provenance of the grade.
  Held to both halves of the published vectors: the 15 that reduce a whole chart
  to the numbers the staging rules read, and the 45 that turn those numbers into
  a classification. The two halves fail separately on purpose -- an
  implementation can be exactly right about every threshold and still stage the
  wrong mouth.
* Four decisions a threshold table alone would not pin, each with its own test:
  the four approximal and two mid sites reduce to TWO independent maxima, so a
  buccal pocket is never reported as interdental attachment loss; an extraction
  socket and an under-gum tooth count as PRESENT, which is also the extent
  denominator; bleeding on a site nobody probed counts in neither half of %BOP;
  and tooth loss attributable to periodontitis raises the stage to III on its
  own, which is the regression the engine's own PR #41 fixed.
* %BOP is rounded half UP, matching the engine's `Math.round`. R rounds a half
  to even, which would have published 12.3 where the engine publishes 12.4.
* `write_fhir()` writes a chart as a HL7 FHIR R4 bundle -- the inverse of
  `read_fhir()`, and the half that makes the package usable against a FHIR
  server in both directions. It reproduces what the engine's own exporter
  produces for the same chart: all seven published golden bundles are rebuilt
  from the payloads they were built from, resource for resource and value for
  value. That is what the goldens' newly published inputs are for -- without
  them a fixture can only hold a reader to account.
* The one documented difference from the engine's own output is named, counted
  and located rather than tolerated: a payload may carry tooth keys that are not
  FDI permanent teeth, the specification requires a reader to IGNORE them, so
  they are not in the chart and nothing about them can be written back. Of the
  eight such keys in the `mixed` fixture exactly one carries a finding the
  exporter wrote at all.
* Every engine-local display the writer emits is read from the vendored
  CodeSystem, which carries all 222 of them, and a test asserts that for every
  local coding in every rebuilt bundle. The one vocabulary still retyped is the
  seven ICDAS II score descriptions: ICDAS is an external standard, so its text
  is in neither the engine's CodeSystem nor the axis spec. The first attempt at
  that table was wrong in all seven entries and the goldens caught it.
* A caries component names the SCALE its severity is on: the same 0-6 number is
  an ICDAS depth on an unfilled surface and a CARS activity grade on a filled
  one, published under different systems, and the filling's presence is the only
  thing that tells them apart. No golden bundle has a surface that is both
  carious and filled, so this has a test of its own.
* `odontogram_axes()` gained a `plan_service` column -- whether a planned change
  on that axis becomes a `ServiceRequest`. It comes from engine 2.9.1 commit
  `de07e2d`, which publishes it: the plan chart can differ from the status chart
  on any axis, and only an intervention is a service, but nothing in an axis's
  own shape says which kind it is. Retyping the list of fourteen would have left
  nine of them unchecked, since the `plan` fixture exercises only five.
