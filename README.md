# 🦷 odontogram

[![R](https://img.shields.io/badge/R-%E2%89%A5%204.1-276DC3?style=for-the-badge&logo=r)](https://www.r-project.org/)
[![Status](https://img.shields.io/badge/status-in%20development-yellow?style=for-the-badge)](design/odontogram-r-package-plan.md)
[![License](https://img.shields.io/badge/license-MIT-orange?style=for-the-badge)](LICENSE.md)
[![Spec](https://img.shields.io/badge/spec-payload%202.22-blue?style=for-the-badge)](https://github.com/ZoliQua/React-Advanced-Odontogram/tree/main/spec)

An R package for **clinical dental charting** — per-patient odontograms and
periodontal charts drawn from reference tooth anatomy, the scientific indices
the dental literature actually uses, HL7 FHIR R4 interoperability, and the
examiner-reliability statistics that oral-health survey methodology requires.

> **This is the official R implementation of [React Advanced Odontogram](https://github.com/ZoliQua/React-Advanced-Odontogram)**
> (npm: [`react-advanced-odontogram`](https://www.npmjs.com/package/react-advanced-odontogram)).
> The clinical contract — the axis vocabulary, the chart document, the 2017
> periodontal classification and the tooth anatomy — is **published by the
> engine** and consumed here as a pinned, vendored specification release. This
> package is a second, independently conformant implementation of it, not a
> fork and not a rewrite: it runs the engine's own conformance fixtures as
> ordinary `testthat` tests, so a disagreement between the two becomes a failing
> test rather than a silent difference between two published tools.

⚛️ **Original project:** https://github.com/ZoliQua/React-Advanced-Odontogram \
🅰️ **Angular port:** https://github.com/ZoliQua/Angular-Advanced-Odontogram \
🔗 **Live demo of the original:** https://react-advanced-odontogram.vercel.app/

## ⚠️ Status

**Early development. Nothing is released, no function is stable, and the package
is not on CRAN.** The implementation plan, including what is in scope and what
is deliberately blocked, is in
[`design/odontogram-r-package-plan.md`](design/odontogram-r-package-plan.md).

| Phase | What it delivers | State |
|---|---|---|
| 0 | The published specification, in the engine repository | ✅ complete |
| 1 | Core data model and I/O (engine JSON, FHIR R4, tidy frames) | 🚧 in progress — spec, axis vocabulary, schema validation, chart I/O, the tooth/surface/site frames and FHIR R4 reading (findings, the periodontal panel and the case evidence) are in; FHIR writing is next |
| 2 | The indices | ⬜ not started |
| 3 | Graphics (`grid`, with a ggplot2 adapter) | ⬜ not started |
| 4 | Statistics and examiner reliability | ⬜ not started |
| 5 | CRAN submission and software paper | ⬜ not started |

## 📐 Why it is built this way

A clinical index is only worth as much as the agreement between the tools that
compute it. The risk in writing a second implementation is not that it is hard
— it is that the two **drift apart silently**. That is not hypothetical: a
periodontal staging defect (periodontitis tooth loss of 1–4 teeth must raise the
case to at least stage III) was found and fixed in the engine in November 2026.
An independent R reimplementation would have carried the same defect, with
nothing anywhere to signal that the two no longer agreed.

So the clinical contract has exactly one home:

```
React-Advanced-Odontogram (engine, TypeScript)        odontogram (this package, R)
  src/registry/axes.ts  ──┐                             ┌── an R implementation
  perioClassification.ts  │                             │   of the same spec
  fhir/ terminology       ├──► spec release ───────────►│
  teeth-svgs/measured/    │    (versioned tarball)      │
  conformance goldens   ──┘                             └── runs the SAME goldens
```

The engine publishes, on every release:

| Artifact | What it fixes |
|---|---|
| `axes.json` | the clinical vocabulary — 44 axes, 130 values, with their FHIR mapping |
| `payload.schema.json` | the chart document, as JSON Schema 2020-12 |
| `perio-classification-vectors.json` | the **behaviour** of the 2017 staging rules — 45 input/output pairs, one per branch |
| `geometry/` | the 40 measured tooth templates, flattened to polygon rings |
| `terminology/` | the HL7 FHIR CodeSystem and ValueSets |
| conformance goldens | a round-trip payload and a FHIR bundle, byte for byte |

This package vendors a pinned version of that release under `inst/spec/` and
treats it as read-only data. `verify_spec()` checks it against the
digests the engine published and requires every published file to be either
vendored or **recorded as a deliberate omission** — so a hand-edited value set,
a file lost in packaging, or a release that grew a file nobody noticed all fail
a test by name rather than quietly changing what this package believes the
contract to be. The currently pinned release is **engine 2.9.1, payload 2.22**. A clinical axis, an enum value or a bound is
therefore **never retyped into R source** — it is read from the spec, which is
also why adding an axis in the engine surfaces here without an R code change.

Flattening the anatomy to polygon rings at spec-build time is what lets a
clinical chart be drawn with nothing but `grid::polygonGrob` — **no system
dependency**, no `V8`, no `librsvg`, no `grImport2` — and it is why the R
drawing and the TypeScript chart are identical *by construction* rather than by
effort.

## 🧭 What it will do that no R package does

[`tooth`](https://cran.r-project.org/package=tooth) is the closest existing
package and it is a serious one: it owns **cohort-level caries epidemiology**,
with DMFT/DMFS, ICDAS-coded lesion thresholds and a ggplot2 population heatmap.
This package is not a replacement for it, and the comparison below is about
coverage, not quality.

What is absent from the R ecosystem entirely:

- **Periodontics.** Probing depth, gingival margin, clinical attachment level,
  bleeding on probing, recession, furcation, mobility, plaque — six sites per
  tooth — plus 2017 World Workshop staging/grading/extent, CDC/AAP case
  definitions, and **PISA**, the periodontal inflamed surface area used
  throughout the periodontal-systemic literature.
- **Everything that is not caries.** Endodontics and pulp diagnosis, prosthetics,
  implants and peri-implant disease, orthodontics, tooth wear, discoloration,
  resorption.
- **Interoperability.** HL7 FHIR R4 in and out, with LOINC and ICD-10 codings
  and a published terminology package.
- **The individual patient.** A real per-patient clinical chart on real tooth
  anatomy, rather than proportions across a cohort on an abstract grid.
- **Examiner reliability.** Weighted kappa, Fleiss kappa, ICC, Bland–Altman —
  a methodological requirement of every WHO-style oral health survey.
- **Correctly clustered comparisons.** Teeth are nested in mouths and sites in
  teeth; a site-level or tooth-level comparison needs a mixed model or GEE, not
  a t-test on person-level means.

Scope is frozen deliberately. An index whose data the chart document cannot
represent — BEWE, OHI-S, CPITN, Dean's index and others — is **blocked and
listed as blocked**, not approximated. See section 6b of the plan.

## 📦 Installation

Not on CRAN yet. From source:

```r
# install.packages("remotes")
remotes::install_github("ZoliQua/R-Odontogram")
```

## 📄 Licence

[MIT](LICENSE.md) © 2026 Zoltán Dul — the same licence as the engine.

Tooth anatomy is derived from the engine's generated template set; its
provenance is documented in the engine's
[`THIRD-PARTY-NOTICES.md`](https://github.com/ZoliQua/React-Advanced-Odontogram/blob/main/THIRD-PARTY-NOTICES.md).

## 🤝 Contributing

Bug reports, index implementations with citations, test vectors from the
literature, documentation and vignettes are all welcome. Please read
[CONTRIBUTING.md](CONTRIBUTING.md) first — in particular the rule that the
clinical contract is defined in the engine repository and is never hand-edited
here — and [CODE_OF_CONDUCT.md](CODE_OF_CONDUCT.md).

Security reports: [SECURITY.md](SECURITY.md).

## 📚 Citation

See [CITATION.cff](CITATION.cff). Please cite both this package and the engine,
which is where the specification and the reference implementation live.
