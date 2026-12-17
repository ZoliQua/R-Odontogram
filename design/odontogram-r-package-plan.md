# `odontogram` — an R package for clinical dental charting, scientific indices and graphics

Draft plan, 2026-12-12. Written in English deliberately: the engine's docs are
English-source-of-truth, and this package is aimed at CRAN and an
English-language software paper.

---

## 0. What we are actually competing with

`tooth` is NOT a toy. Verified from CRAN on 2026-12-12:

| | `tooth` 0.5.0 |
|---|---|
| Published | 2026-07-22, MIT, DOI 10.32614/CRAN.package.tooth |
| Authors | David Selvaraj, Suchitra Nelson (Case Western) |
| Imports | dplyr, ggplot2, patchwork, purrr, rlang, tibble |
| Indices | DMFT, DMFS, dmft, dmfs — with ICDAS-coded lesion thresholds (D3 default, D1 optional), root caries tallied separately |
| Graphics | `build_odontogram()` — a ggplot2 **population heatmap** of tooth surfaces, stratified panels, t-test/Wilcoxon significance stars |
| Numbering | FDI, Universal, internal quadrant. **No Palmer, no Zsigmondy** |
| Data | `sim_exam`, 20 simulated patients |
| Exports | 10 functions + 1 dataset |

So the honest gap analysis is not "they do notation, we do medicine". They own
**cohort-level caries epidemiology**. Where they have nothing at all:

1. **Periodontics — zero.** No PD, CAL, BOP, recession, furcation, mobility,
   plaque, no staging, no case definitions. This is roughly half of clinical
   dentistry and all of the modern periodontal literature.
2. **Everything that is not caries.** No endodontics, prosthetics, implants,
   peri-implant disease, orthodontics, tooth wear, fluorosis, discoloration,
   resorption.
3. **Interoperability — none.** No FHIR, no LOINC, no SNOMED, no ICD-10, no
   schema. Input is whatever columns you happen to have.
4. **The individual patient.** `build_odontogram()` draws *proportions across a
   cohort* onto an abstract 9-cell-per-tooth grid. There is no per-patient
   clinical chart, and no real tooth anatomy.
5. **Reliability statistics — none.** Examiner calibration (kappa, ICC) is a
   methodological requirement of every WHO-style oral health survey, and the
   package cannot do it.
6. **Monolingual.**

The name `odontogram` is free on CRAN (`/web/packages/odontogram/index.html`
returns HTTP 404).

## 1. What we already own — and why that is the whole argument

This is not a greenfield project. The TypeScript engine already contains, today,
tested and versioned:

- **Payload 2.22** — a versioned clinical document covering ~40 clinical axes:
  caries per surface with unified ICDAS/CARS severity and separate radiographic
  depth (E1–D3), fillings with material and defect type, root caries graded,
  endo + AAE pulp diagnosis + Latin pulp subtypes, apical diagnosis + periapical
  lesion subtype, resorption, prosthetics and implants, peri-implant 2018
  staging, orthodontic appliance/drift/vertical/rotation, typed edge and
  cervical wear, discoloration cause, and a dual **status vs plan** chart with a
  per-axis diff.
- **A full periodontal record** — 6 sites per tooth (PD, GM signed, BOP,
  suppuration), derived CAL and recession, Cairo RT1–3, Glickman furcation,
  mobility, O'Leary plaque, Silness-Löe PI, Löe-Silness GI, Mombelli mPI/mBI,
  keratinized gingiva width, gingival thickness phenotype, Miller class, CEJ
  visibility, root concavity.
- **2017 AAP/EFP staging, grading and extent** — a dependency-free pure
  derivation (`perioClassification.ts`) with clinician overrides per axis, plus
  case context (age, smoking, HbA1c, tooth loss, max RBL%).
- **FHIR R4 export** — periodontal-panel Observations (LOINC 74029-0) with
  per-site components (32910-2, 32911-0, 32912-8, 34015-8), ICD-10 Conditions
  (K05.1/K05.2/K05.3) with typed stage entries and evidence references, plus a
  **published terminology package**: 1 CodeSystem and ~30 ValueSets.
- **40 generated anatomical tooth templates** carrying machine-readable
  registration points (`data-cej-y`, crown/cervical extents, implant platform,
  bridge anchors) and a declarative layer-id vocabulary (`caries-buccal`,
  `caries-root`, `calculus`, `abscess`, `amalgam`, `composite`, …) switched by a
  single `data-active` attribute. Provenance documented in
  `THIRD-PARTY-NOTICES.md`; no external illustration is copied.
- **A declarative axis registry** (`src/registry/axes.ts`) — the clinical
  vocabulary is already data, not prose.
- **A parity discipline** — SVG fingerprints, roundtrip goldens, API surface and
  FHIR goldens that must stay byte-identical.
- 14 UI languages.

The R package is therefore not "write a dental package". It is **publish the
contract we already have, and give it a second, statistical implementation.**

## 2. The architecture decision

The one real risk is **two implementations of the same clinical logic
diverging.** This is not hypothetical: a periodontal staging bug (tooth loss of
1–4 teeth must give at least stage III) was fixed in the engine on 2026-11-28.
Had R carried its own copy of `deriveStage`, that bug would now need fixing
twice, and nothing would have told us.

Rejected options:

- **Reimplement independently in R.** Fastest start, guaranteed divergence.
- **Call the TypeScript engine from R via V8.** CRAN-hostile (system
  dependency), and the engine's rendering is DOM-bound.

**Chosen: one normative spec, two implementations, one conformance suite.**

```
React-Advanced-Odontogram (engine, TS)          odontogram (new repo, R)
  src/registry/axes.ts  ──┐                       ┌── R implementation
  perioClassification.ts  │                       │   of the same spec
  fhir/*                  ├─► spec release ──────►│
  teeth-svgs/measured/    │   (versioned tarball) │
  parity + FHIR goldens ──┘                       └── runs the SAME goldens
```

The engine's CI emits `odontogram-spec-X.Y.Z.tar.gz` containing:

- `axes.json` — every clinical axis, its value set, labels and FHIR mapping
- `payload-2.22.schema.json` — JSON Schema for the document
- `terminology/` — the CodeSystem and ValueSets already published
- `geometry/` — tooth outlines flattened to polygon data (see §6)
- `conformance/` — the golden fixtures, plus **new** derivation vectors: input
  → expected stage/grade/extent, input → expected index values

The R package **vendors** a pinned spec version into `inst/` and runs the
conformance fixtures as ordinary `testthat` tests. No network, no system
dependency, CRAN-clean, and a divergence becomes a failing test in CI rather
than a silent disagreement between two published tools.

This is also the publishable contribution: *a versioned, FHIR-mapped, open
dental charting standard with two independently conformant implementations and
reference anatomy.* That is a software paper. "Another DMFT function" is not.

## 3. Repository layout

New repo `ZoliQua/R-Odontogram` (renamed from `ZoliQua/odontogram` on
2026-12-17 -- there are several odontogram repositories and the name now says
which one this is; the R PACKAGE is still named `odontogram`, since that is
what `library()` and the CRAN namespace use). R package at the root (CRAN
requires it):

```
DESCRIPTION  NAMESPACE  LICENSE        # MIT, matching the engine
R/
  spec.R          # load + validate the vendored spec
  io-payload.R    # read/write engine JSON (2.x, with migration)
  io-fhir.R       # read/write FHIR R4 bundles
  chart.R         # the `odontogram_chart` S3 class
  tidy.R          # as_tibble(): tooth-level, surface-level, site-level
  idx-caries.R    idx-perio.R    idx-wear.R    idx-hygiene.R
  idx-reliability.R
  geometry.R      # vendored polygons -> grid grobs
  plot-chart.R    plot-perio.R    plot-cohort.R
  summary.R       report.R
inst/
  spec/           # the pinned spec release, vendored
  extdata/        # example payloads + FHIR bundles
tests/testthat/
  test-conformance-*.R   # the engine's own goldens
vignettes/
  introduction.Rmd  periodontics.Rmd  cohort-analysis.Rmd  interop-fhir.Rmd
```

## 4. Phase 0 — extract the spec (in the ENGINE repo)

This phase is worth doing **even if the R package never ships**: it closes the
engine's own top open item (issue #36, a typed DOM-free payload contract) and
removes the `type Any = any` boundary that already cost the host three
silent-data-loss defects when it hand-wrote `types.ts`.

1. Emit `axes.json` from `src/registry/axes.ts` at build time, with a test that
   it round-trips the registry.
2. Generate `payload-2.22.schema.json` and validate every existing golden
   payload against it. Any golden that fails is a real finding.
3. Add derivation conformance vectors: a table of
   `PerioDerivationInput → {diagnosis, stage, grade, extent}` covering every
   branch of `derivePerioClassification`, exported as JSON.
4. Flatten the 40 measured templates to polygon geometry, reusing the existing
   `tools/toothgen/svgpath.py` parser. Output one JSON per template: per layer
   id, a list of closed rings in template coordinates, plus the registration
   attributes verbatim.
5. Bundle and attach to the `v*` release the GitHub Actions workflow already
   builds.

**Deliverable:** a spec tarball on every engine release. **Risk:** low —
additive, generated, covered by the existing parity suite.

## 5. Phase 1 — R core: data model and I/O

- `read_odontogram(path|json)` → `odontogram_chart`, validating against the
  vendored schema and migrating 1.4 → 2.22 the way the engine's importer does.
- `read_fhir(bundle)` / `write_fhir(chart)` — R4, with the same LOINC/ICD-10
  codings and the same R4 `component.bodySite` backport extension. This makes
  the package usable against any FHIR server, not just our files.
- `as_tibble(chart, level = c("tooth", "surface", "site"))` — the tidy bridge.
  Site level is the one `tooth` cannot express at all.
- `odontogram_chart()` constructor + validator so R users can build a chart from
  their own data frames and still get schema-checked output.
- Factor levels, labels and units all come from `axes.json`, so adding an axis
  in the engine surfaces in R without an R code change.

**Deliverable:** standards-based I/O. Already beyond `tooth`'s `pivot_to_long()`.

## 6. Phase 2 — the indices

The scope has to be **frozen**, or "every scientific metric" never ends. Two
tiers, split by an honest criterion: whether the current payload already carries
the data.

### 6a. Computable from payload 2.22 today

| Index | Reference |
|---|---|
| DMFT / dmft, DMFS / dmfs | Klein & Palmer 1938; WHO Oral Health Surveys 5th ed. 2013 |
| ICDAS II severity distributions | Ismail et al. 2007; ICCMS (Pitts & Ekstrand 2013) |
| SiC Index | Bratthall 2000 |
| Root Caries Index | Katz 1980 |
| Care Index, Restorative Index, Treatment Need | WHO 2013 |
| 2017 staging / grading / extent | Tonetti, Greenwell & Kornman 2018 |
| CDC/AAP case definitions | Page & Eke 2007; Eke et al. 2012 |
| **PISA** — periodontal inflamed surface area | Nesse et al. 2008 |
| %BOP | Ainamo & Bay 1975 |
| O'Leary plaque control record | O'Leary et al. 1972 |
| Silness-Löe PI | Silness & Löe 1964 |
| Löe-Silness GI | Löe & Silness 1963 |
| Mombelli mPI / mBI | Mombelli et al. 1987 |
| Glickman furcation | Glickman 1953 |
| Miller recession class; Cairo RT | Miller 1985; Cairo et al. 2011 |
| Peri-implant disease staging | Berglundh et al. 2018 |
| Tooth wear (attrition/erosion/abrasion/abfraction) distributions | — |

PISA is the sharpest single addition: it is widely used in the
periodontal-systemic literature, it is a pure function of PD, CAL and BOP, and
nothing in R computes it.

### 6b. Needs a new payload axis first (engine work, then R)

| Index | What is missing |
|---|---|
| CPITN / BPE | sextant-level scoring; derivable from PD but the sextant reduction must be specified |
| OHI-S | calculus is a boolean today; OHI-S needs graded DI-S/CI-S on six index teeth |
| BEWE | wear is typed but not graded 0–3 per sextant |
| Smith & Knight TWI | per-surface wear grading |
| Dean's index / TFI | fluorosis is a discoloration *cause*, not a graded score |
| DAI, IOTN | need occlusal measurements the chart does not hold |
| PUFA / pufa | derivable in part from apical diagnosis; the U/F mapping needs a decision |

Being explicit about 6b is the point. Claiming BEWE when the data model cannot
represent it would be the kind of error that a reviewer catches and a clinician
trusts.

**Every index gets:** a cited Rd page, a test vector taken from the source
publication where one is published, and an explicit `NA` policy for partial
mouths — the standard silent-failure mode of every DMFT implementation.

## 7. Phase 3 — graphics

Three distinct plot families; `tooth` only has the third.

1. **`plot_chart()` — the per-patient clinical odontogram.** Real anatomy from
   the vendored geometry, every clinical layer, status/plan side by side.
   Nothing like this exists in R.
2. **`plot_perio()` — the periodontal chart.** Two arches (buccal aspect above,
   lingual below, crowns facing a central index band), CEJ line, numbered mm
   grid, pocket and margin curves — the design the engine already ships.
3. **`plot_cohort()` — the population heatmap.** `tooth`'s territory, done on
   real anatomy, with per-site rather than per-surface resolution, and defensible
   statistics (see §8) in place of unadjusted t-tests.

**Graphics engine decision: `grid`, with a ggplot2 adapter.** Not ggplot2 as the
primary. Reasons: a clinical chart is a precise geometric drawing and ggplot2's
coordinate system fights that; and `grImport2`/`gridSVG` would add a system
dependency that CRAN users on Windows will hit. By flattening the SVG paths to
polygon rings at spec-build time (§4.4) the R side needs only
`grid::polygonGrob` and `grid::pathGrob` — **zero system dependencies** — while
`geom_odontogram()` wraps the identical data for ggplot2/patchwork users.

Both implementations drawing from the same flattened geometry means the R plot
and the TypeScript chart are **identical by construction**, not by effort.

**What the geometry turned out to be** (established while vendoring it, and
load-bearing for the drawing code):

- An `svgLayer` in `axes.json` may name a `<g>` LAYER or a single `<path>`
  SHAPE. Eleven of the twenty-one name a shape — all the `endo-*` ones, three
  of the caries surfaces, `parodontal`, `tooth-under-gum` and
  `no-tooth-after-extraction`. A lookup that searches only layers finds half
  the drawing instructions and silently skips the rest.
- The render switch is `style.display`. An inactive element ships
  `display: none` in its published style (80 of template 11's 276 shapes), so
  activating a finding means overriding that declaration, not adding an
  element. `data-active` is the engine's own switch and is deliberately not
  published.
- `caries-lingual` exists ONLY on the 14 occlusal templates. That is not a gap:
  on a buccal-aspect drawing the lingual surface is behind the tooth and there
  is nothing to paint. `plot_chart()` must therefore either draw the occlusal
  aspect or say that a lingual lesion is not shown — quietly dropping the shape
  would be a chart that disagrees with its own data.
- A template's origin is not always 0: one drawing has a negative `minX`.
- The FDI tooth -> template mapping with its mirror and rotation was the
  seventh contract gap and is now CLOSED: engine `51064c0` publishes
  `spec/anatomy.json` (document shape 1.0.0), read here by `tooth_placements()`
  and `anatomy_transform()`. The transform convention is published in words
  beside the data, because that is the half of it that cannot be inferred.

### 7.1 What Phase 3 turned out to be — COMPLETE 2026-12-16

All three plot families are implemented, on `grid`, with the ggplot2 adapter.
`R/paint.R`, `R/plot-chart.R`, `R/plot-perio.R`, `R/plot-cohort.R` and
`R/geom-odontogram.R`; 130-odd assertions over four test files, mutation-probed.

**The eighth contract gap had to be closed first.** `axes.json` publishes an
`svgLayer` for only 21 of the 39 activations, and only where the activation is
a clean id. Restorations, fillings, broken/radix/crownprep substrates, the pulp
glyphs and the per-surface recurrent-caries and defect markers were decided in
engine code by naming conventions written down nowhere. Engine `93b774b`
publishes `spec/render.json`, derived by RUNNING the renderer over probe
states; `R/render.R` reads it and `tooth_layers()` resolves a record to the ids
it shows. The drawing code therefore holds no clinical knowledge at all.

What the drawing work established, beyond §7's list:

- **`clearLayers` is load-bearing and not a convenience.** Twenty-odd elements
  per template ship VISIBLE and must be hidden unless a finding activates them
  — the implant body, the milk-tooth crown, one layer per restoration material.
  Falling back to the published `display` for those draws every sound tooth as
  an implant wearing six crowns at once. The fallback is still needed for ids
  no rule ever names, which is what makes a contract derived from ONE probe
  template safe on the other thirty-nine.
- **Orientation is the one thing a drawing cannot be wrong about, and it is
  not published.** An SVG counts y downwards; `grid` counts it upwards. The
  published coordinates go in as they stand and the VIEWPORT is reversed, once,
  which puts the maxilla's roots above its crowns where they belong. Reversing
  it in the data instead — or forgetting to — yields a plausible-looking chart
  of an impossible mouth, and no test of layer resolution catches it. Two tests
  now pin it, against the artwork's own `bone-base` and published crown width.
- **The chart's column order is NOT `fdi_teeth()`.** A chart document stores
  the lower arch from the patient's LEFT; drawn in that order the two arches sit
  diagonally opposite each other. The arches are each CENTRED rather than
  aligned column by column, because a lower incisor is not the width of the
  upper one it occludes with.
- **There is no published millimetre scale.** No registration point, no
  `index.json` field, nothing. The perio chart's grid is therefore fitted to the
  teeth — `mm_max` millimetres reach the mean root apex — and documented as a
  drawing scale rather than a measurement. Deriving one from a textbook cervical
  width would have been a clinical constant retyped into R, which is the thing
  this package does not do.
- **An SVG root clips to its viewBox, so each tooth is clipped to its own.**
  Without it the bone-and-gum backdrop, which every template draws wider than
  its box, paints over its neighbours in whatever order they happen to be drawn.
- **Stroke widths are published in template units and `grid`'s `lwd` is in
  1/96 inch**, so the conversion happens in `makeContent()` at draw time. Frozen
  into the grob it would be right at exactly one figure size.
- **Gradient fills are flattened to the mean of their stops.** `grid` can draw
  a real gradient, but only on a device that supports patterns and at the cost
  of a fill that silently disappears on one that does not. A gradient on a tooth
  is shading, not information; `tooth_geometry()` still publishes it in full.
- **`odontogram_tokens()` reads the themable colour table back out of the
  artwork** rather than restating `tools/toothgen/palette.py`. 69 tokens, each
  with the default written beside it in the drawings, so a colour the engine
  changes arrives here by re-vendoring.

**The ggplot2 adapter is a GEOM, not an annotation.** `geom_odontogram()` maps
a data frame of teeth to the arch — one row is a tooth, `fill` is a scale —
which is exactly what a cohort heatmap is, so every ggplot2 scale, palette and
facet works on a dental arch for free. `ggplot2` stays in `Suggests` and the
`ggproto` object is built in `.onLoad()`, because a suggested package cannot be
relied on while the namespace is byte-compiled.

### 7.2 What §7 still wanted, found by re-reading it — CLOSED 2026-12-16

§7.1 was written from what had been built rather than from what §7 asked for,
and three of §7's own requirements had not been met. Checking a phase against
its own specification rather than against its implementation is the lesson, and
it cost one re-read to find all three.

- **`plot_chart()` had no status-and-plan view.** §7 item 1 asks for "status/plan
  side by side"; `side` chose one or the other. `side = "both"` now draws the
  pair, STACKED — a chart is four times wider than tall, so a horizontal pair is
  a strip no device shows legibly, and the deviation from the word is stated
  rather than quiet.
- **The unshowable lingual lesion was documented, not said.** §7 is explicit:
  `plot_chart()` "must therefore either draw the occlusal aspect or SAY that a
  lingual lesion is not shown — quietly dropping the shape would be a chart that
  disagrees with its own data." It was said in the manual page, which the person
  reading the chart does not have open. It is now reported at draw time, by
  name, and carried on the grob as `unshown`.

  The mechanism is the find worth keeping: the contract publishes a rule for
  such a finding with an EMPTY effect — `caries=caries-lingual` fires in the
  front view and switches nothing on. That empty rule is the view stating it has
  no drawing, so the detection reads the contract rather than naming a surface
  in R. Comparing the two views' LAYER sets instead, which was the first
  attempt, reports cusps, fissures and beauty highlights: the two drawings name
  their own anatomy differently, and almost none of that difference is
  information.
- **The perio layout was the retired one.** §7 asks for "buccal aspect above,
  lingual below, crowns facing a central index band — the design the engine
  already ships", which is the engine's UI-3a. What was built oriented the teeth
  per ARCH, so an arch's two aspects were the same drawing twice and the facing
  happened between the arches; and there was no central band at all, which left
  the tooth numbers colliding with the next band's caption.

  Orientation now follows the ASPECT and is uniform across arches, as
  `buildBuccalArchSvg`/`buildPalatalArchSvg` do it, with two of the four bands
  turned over about the CEJ to get there. The central band carries the tooth
  numbers once per arch and the whole-tooth indices. Three tests pin the
  orientation — a root reaches further than a crown and must be the end the
  measurements run into; an arch's two aspects are exact mirrors about their own
  baselines — and all three catch the three mutations that matter (orientation
  per arch, no flip, inverted flip).

The pattern from §7.1 held once more: **the perio chart's orientation was wrong
in a way no existing test could see**, for the same reason the odontogram's
nearly was. A chart of an impossible mouth passes every assertion about band
order, curve values and grob names.

## 8. Phase 4 — statistics and reliability

The methodological layer, entirely absent from `tooth`:

- **Examiner calibration:** Cohen's kappa, linearly and quadratically weighted
  kappa, Fleiss kappa, ICC (Shrout & Fleiss 1979), Bland-Altman for mm
  measurements. Required by WHO survey methodology.
- **Clustered data done correctly.** Teeth are nested in mouths and sites in
  teeth. `tooth` compares groups with a t-test on person-level DMFT, which is
  fine there — but any *site*-level or *tooth*-level comparison needs GEE or a
  mixed model. Provide `odontogram_model()` helpers that build the correct
  formula and nesting for `lme4`/`geepack` (as `Suggests`, not `Imports`).
- **Cohort summaries with confidence intervals**, and prevalence with exact
  binomial CIs rather than bare proportions.
- Zero-inflation awareness for DMFT — the canonical count-data trap in caries
  epidemiology.

### 8.1 Examiner calibration — DONE 2026-12-16

`R/agreement.R` and `R/calibrate.R`. The statistics are `cohen_kappa()`,
`weighted_kappa()`, `fleiss_kappa()`, `icc()` (all six Shrout & Fleiss forms)
and `bland_altman()`; `calibrate_examiners()` is the layer that takes the
scores off charts. `DESCRIPTION` had promised "examiner-reliability
statistics" since the first commit, so this was a debt rather than a feature.

**What the contract decides, and what it refuses to.** Three separate
questions, three different answers, all read from `axes.json` at run time:

| Question | Published? | Consequence |
|---|---|---|
| What values may an axis take? | **Yes**, as a closed set per axis | `levels` can default from the contract for a nominal kappa |
| Are those values *ordered*? | **No.** `kind` is `enum`/`set`/`boolean`/`restoration`; `values` is a list in presentation order, which `restorationMaterial` has as much as `mobility` | `weighted_kappa()` has no `levels` default and will not guess |
| What does an empty field mean? | **Yes for ungated axes** (`skipValue`), **explicitly not for gated ones** (`gatingNote`: absence "may mean either 'not charted' or 'did not apply' — never assume the former") | drives which observations are comparable at all |

**The gated-axis rule, refined once during implementation.** The first version
dropped every tooth either examiner left silent, which threw away exactly the
disagreements calibration exists to find. The rule that shipped: if ANY
examiner charted the axis on a tooth, the field demonstrably applied to that
tooth, so the examiners who wrote nothing scored it at the skip value; only a
tooth NO examiner charted is unreadable. The residual assumption — that the
gate does not differ between two examiners' records of the same position — is
documented, and the answer to it is to calibrate `toothSelection` first.

Reading those silences as agreement instead is not a rounding error: on the
suite's own data it turns kappa 0.00 into 0.72, a verdict of "substantial
agreement" assembled from 27 teeth nobody examined.

**Two defects found by probing claims rather than by testing code.**

1. The `weighted_kappa()` refusal **leaked through `calibrate_examiners()`**,
   which defaulted `levels` from the contract before the refusal could fire —
   the guard was bypassed by the layer that most needed it. Caught by a test
   written to assert the refusal survives the wrapper.
2. The **kappa standard errors were all wrong by a factor of `1 / (1 - pe)`** —
   the Fleiss, Cohen & Everitt variance written in its kappa form with
   observed-agreement terms, which needs a `(1 - pe)^4` divisor. A wrong
   variance never moves an estimate and no test about an estimate can see it;
   it just widens every interval, plausibly. Found by checking the analytic
   standard errors against a bootstrap, which is now a test.

Three structural claims are mutation-probed in each file, and every mutation is
caught by the test named for the property it breaks.

**One documented claim turned out to be false and was corrected rather than
kept.** The docs had said a weighted kappa computed on a scale cut down to the
observed grades is not comparable with anyone else's. Grades dropped from the
*ends* change nothing at all — the linear and quadratic weights scale
uniformly, so the ratio is identical, exactly. What does change it is a grade
missing from the *middle*, which is the common case in a small calibration
sample and inflates the result.

### 8.2 Cohort statistics and clustering — DONE 2026-12-16

`R/cohort-stats.R` and `R/model.R`, closing the remaining three bullets.

**Prevalence.** `cohort_prevalence()` gained an exact (Clopper-Pearson)
interval. The clustering argument does NOT bite within a position — each
patient contributes one observation to one row, so the binomial model is
exactly right there. What bites is the approximation: a Wald interval has zero
width at `p = 0`, and a position nobody had decay on is the commonest single
result in a caries survey.

**Zero inflation — the plan's own framing was too generous.** §8 called
zero-inflation "the canonical count-data trap", and it is, but the trap is one
level deeper than that: the standard score test for it (van den Broek 1995)
rejects on purely overdispersed negative-binomial counts with no structural
zeros whatsoever, at a rate of 0.994 to 1.000 in this package's own
simulations. A function named `zero_inflation_test()` reporting "zero
inflation detected" would therefore mislead every user who ran it. So
`dmft_distribution()` reports the test as a test of the POISSON assumption and
pairs it with `dispersion`, which is what separates a caries-free
subpopulation (dispersion near 1) from a long tail (dispersion well above 1).
The score test's nominal 5% size was verified by simulation across mu in
{0.5, 1.5, 3} and n in {50, 200, 1000} before anything was built on it.

**Clustering.** `odontogram_model()` assembles the long frame and the formula
and does not fit anything by itself: `lme4` and `geepack` are `Suggests`, and
`call_text` carries the exact call. A GEE clusters on the mouth; a mixed model
nests teeth inside the mouth below tooth level. A tooth charted at an axis's
skip value is an observation here too, for the same reason as in §8.1 — the
first implementation dropped them and a mouth charted as entirely healthy
contributed nothing.

**Not verified, and said so rather than implied:** `lme4` and `geepack` are not
installed in the development environment, so no fit has ever been executed. The
tests cover the frame, the formula, the nesting, the `lmer`-versus-`glmer`
routing and the refusal when the package is absent. They do not cover a fitted
model.

Four mutations probed; each caught by the test named for the property it
breaks. The score-test variance mutation was caught by the size simulation and
by nothing else — the same lesson as §8.1's standard errors: a wrong variance
is invisible to every test about an estimate.

### 8.3 Still open in Phase 4

Nothing. Phase 4 is complete; Phase 5 (§9) is next.

## 9. Phase 5 — publication

### 9.1 Vignettes and example data — DONE 2026-12-16

Four vignettes, `inst/extdata/`, `data-raw/make-extdata.R`, `_pkgdown.yml`.
`R CMD check --as-cran` rebuilds all four vignettes: OK.

Three decisions worth keeping:

- **The conformance fixtures are not example data.** They are deliberately
  synthetic probes — `mixed` carries fourteen teeth with exactly one axis each
  plus an invalid FDI key `"50"`, which exists to exercise the ignore-this-key
  rule. Only `perio-staged` is a usable example, and the periodontal vignette
  uses it precisely because it is engine output: a periodontal record composed
  by hand can stage differently from anything real software would write.
- **The composed example is schema-validated before it is written.** The
  generator's first run failed on nine teeth, which is the point of validating:
  `fillingMaterial` is a per-tooth string, the surfaces live in
  `fillingSurfaces`, and the schema requires that array to be exactly the key
  set of `fillingSurfaceMaterials`. A plausible-looking nested object would
  have shipped as the package's headline example.
- **The FHIR example is generated, never hand-written**, and round-tripped
  back with a site-level identity assertion. A hand-written bundle drifts from
  the writer the moment either changes.

### 9.1b Scientific gap review — 2026-12-17

A full inventory of what the document records (61 per-tooth fields, 15
case-level, 44 axes) measured against the index literature. One defect and two
tiers of gap.

**The defect, now fixed.** `dmft()` never read `cariesSeverity`. Every charted
lesion counted as decay, so a mouth charted with initial enamel lesions
reported a DMFT of 4 against WHO's 0. See `NEWS.md`.

**Computable from what the chart already records — four now built:**

`eichner_index()`, `occlusal_units()`, `functional_dentition()` and
`kennedy_classification()` are DONE (`R/indices-occlusion.R`). The finding that
shaped the file: these four need FOUR different definitions of "present", and
the package's periodontal rule is a fifth. Eichner counts fixed prostheses, the
twenty-tooth criterion is explicitly without prosthesis, Kayser counted natural
pairs with molars weighted double, Kennedy classifies the edentulous arch so a
space stays a space, and the perio extent denominator treats an extraction
socket as present. One shared presence helper would have made three of them
quietly wrong.

`cpi_sextants()` is DONE (`R/indices-cpi.R`), with three recording protocols:
every tooth in the sextant, the ten epidemiological index teeth, and the six
for under-20s. The index teeth were the hard part and the lesson is worth
keeping: the WHO manuals are a hard 403 on WHO's own hosts, the 1982 paper is
paywalled, and every secondary source names the count and omits the list. The
lists finally came from the index's own author -- Ainamo, Nordblad & Kallio
(1984), whose abstract spells out both sets while arguing for the shorter one.
Searching for the author's *later* work beat searching for the definition.

The WHO manual was obtained afterwards, by hand, and settled four open
questions at once. It **confirms the ten index teeth** in its Fig. 7, tooth
for tooth with Ainamo 1984 -- two sources thirty years apart agreeing, which
is worth more than either alone. It **states the substitution rule** that an
earlier revision left out as unconfirmable, so that rule is now implemented
and flagged by a `substituted` column. It **withdraws the treatment-need
mapping** outright, which turns a sourcing gap into a settled decision: the
manual says recording specific treatment needs for individual teeth is no
longer recommended, and its periodontal chapter has no TN table. And it
**does not contain the sextant-exclusion threshold** this package codes, which
moved that one rule from "sourced" to "secondary sources alone" -- documented
rather than quietly left as it was. The lesson generalises: getting the
primary source did not only fill gaps, it demoted something already built.
Peer-reviewed grounding came from Lorenzo-Erro et al. 2022, which compares the
two WHO protocols head to head and quantifies the partial protocol's
underestimation (~20% moderate-severe, ~60% severe).

**This tier is now closed.** Everything in it that the chart can support is
built; what remains in it is not buildable from this document.

**Not computable -- the chart does not record what the index needs:**

| Index | What is missing |
| --- | --- |
| BEWE; Smith & Knight TWI | the chart records wear TYPE (attrition/erosion/abrasion/abfraction), not a grade |
| Dean's index; TFI | `discoloration = fluorosis` is binary, with no 0-5 grade |
| OHI-S | needs graded 0-3 debris and calculus; the chart has both as booleans |
| DAI; IOTN | occlusal measurements (overjet, overbite, irregularity in mm) are not recorded at all |
| PUFA | `apicalDx` gives the abscess and `radix` most of the pulpal involvement, but ulceration and fistula are not recorded |
| PISA | the site-level input is complete; the published tooth-specific area constants are not available |

None of these is approximated. The policy is the one the package already
follows: an index whose inputs are absent is absent, rather than computed from
a substitute that makes it look available.

### 9.2 Still open in Phase 5

- **GitHub Pages is not enabled on the repository** (`has_pages: false`), so the
  pkgdown site has no home yet. The workflow is written and the `url:` is in
  `_pkgdown.yml`, but the `URL:` field in DESCRIPTION was reverted and the
  workflow held back: advertising `https://zoliqua.github.io/R-Odontogram/` while
  it 404s is a self-inflicted `R CMD check` NOTE, and a deploy job on a
  Pages-less repository fails on every push. Both land together once Pages is
  enabled — that is a repository setting, and publishing a public site is the
  maintainer's call.
- `CITATION.cff` is **done** and validates against the CFF 1.2.0 schema. It
  carries no DOI of its own on purpose -- nothing is released or archived, and
  the engine's DOI belongs to the engine, which it cites as a `references`
  entry instead. No `inst/CITATION` was added: without a published reference to
  cite, R's own citation generated from DESCRIPTION is the correct one, and a
  hand-written `inst/CITATION` would only restate it and then drift.
- Still open: the JOSS paper, Zenodo archiving, CRAN submission.
- The remaining `R CMD check` NOTE is "New submission" plus "Version contains
  large components", both expected for an unreleased `0.0.0.9000`.

### 9.3 Original scope


- Four vignettes (§3), `pkgdown` site, `NEWS.md`, `CITATION.cff` (the engine
  already maintains one).
- CRAN submission: the usual two to three rounds. `R CMD check --as-cran` with
  zero NOTEs is the gate.
- Paper: **JOSS** is the fastest fit for a software contribution with open
  review. A dental-domain alternative is *Community Dentistry and Oral
  Epidemiology* or *BMC Oral Health*, which reaches the clinical audience but
  reviews slower. The *spec + two conformant implementations* framing is what
  makes it a contribution rather than a package announcement.
- Zenodo archiving is already wired for the engine; mirror it here.

## 10. Risks

| Risk | Mitigation |
|---|---|
| **Scope collapse** — "every scientific metric" is unbounded | §6 freezes the list into 6a / 6b with a stated criterion |
| **Two implementations diverge** | §2 conformance fixtures, run in both CI pipelines |
| **CRAN graphics dependencies** | §7 flattens geometry to data; `grid` only |
| **Clinical correctness** | Every index cited; test vectors from the source papers; 6b blocked rather than approximated |
| **Index definitions are genuinely contested** (CPITN sextant reduction, CDC/AAP thresholds) | Make the threshold an argument with a documented default, as `tooth` does for `decayed_codes` |
| **Maintenance load** — a second language to keep green | The spec is generated; R consumes it. An engine axis addition is a data change in R, not a code change |
| **Artwork provenance under academic scrutiny** | Already documented in `THIRD-PARTY-NOTICES.md`; one review pass before paper submission |

## 11. Effort

Part-time, honest ranges:

| Phase | Effort |
|---|---|
| 0 — spec extraction (engine) | 1–2 weeks |
| 1 — R core I/O | 2–3 weeks |
| 2 — indices (6a only) | 4–6 weeks |
| 3 — graphics | 3–4 weeks |
| 4 — statistics | 2 weeks |
| 5 — CRAN + paper | 3–4 weeks + review latency |

**~4–6 months part-time** to a CRAN release with 6a. Phase 6b is a separate
engine arc afterwards.

The first genuinely shippable milestone is **Phase 0 + 1 + the periodontal half
of 6a**, which is already a package that does something no R package does.

## 12. Open decisions

1. **R-only, or spec-shaped for Python too?** The nearest competitor to 6a
   outside R is a Python project (`dentindices`). The spec-first architecture
   makes a Python implementation mostly free later. Recommendation: R first,
   spec kept language-neutral.
2. **Does the R package re-derive the 2017 classification, or only read the
   engine's result?** Recommendation: re-derive, conformance-tested — otherwise
   R cannot analyse a cohort charted by anyone else's software.
3. **CPITN sextant reduction** needs a clinical decision before 6b.
4. **Journal target** — JOSS or a dental journal.
5. **Geometry shipping format (Phase 3)** — DECIDED and IMPLEMENTED 2026-12-15: ship ONE
   format, a compressed `.rds` built at vendor time from the published
   `spec/geometry/` JSON, with the JSON's own digests kept in `VENDORED.json`.
   The engine publishes 41 JSON files totalling 8.2 MiB; vendoring them raw
   would make the installed package larger than everything else in it put
   together, and parsing them at draw time would cost a second or two per
   chart. The `.rds` is built, not authored — `verify_spec()` checks the
   digests of the JSON it was built FROM, so the contract being verified stays
   the engine's published artifact and not a derived file nobody can compare
   against anything. Shipping both formats was offered and is not taken: two
   copies of the same anatomy can drift, and the JSON's only advantage here is
   being readable by hand, which the engine's own repository already provides.
