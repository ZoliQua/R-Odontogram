# odontogram-spec 2.9.1

The published clinical contract of [React Advanced Odontogram](https://github.com/ZoliQua/React-Advanced-Odontogram),
as one versioned unit. MIT licensed, the same as the engine.

Built from `react-advanced-odontogram` 2.9.1 (commit `1cee62715cc4d7a129c515befa47d88b6b458812`).

## What is in here

| Path | What it is |
|---|---|
| `axes.json` | The clinical-axis vocabulary: 44 axes, their value sets, labels and FHIR mappings. Document shape `1.0.0`. |
| `payload.schema.json` | JSON Schema 2020-12 for the chart document the engine writes (payload `2.22`). |
| `perio-classification-vectors.json` | Input/output vectors for the 2017 AAP/EFP staging, grading and extent derivation — one per branch. |
| `geometry/` | The 40 measured tooth templates flattened to polygon rings (41 files incl. `index.json`). Document shape `1.0.0`. |
| `terminology/` | The engine's FHIR R4 CodeSystem and ValueSets (35 files), canonical base `https://github.com/ZoliQua/React-Advanced-Odontogram/fhir`. |
| `conformance/` | Golden fixtures a second implementation can be held to. |
| `MANIFEST.json` | Every file above with its size and sha256. |

## How to use it

Vendor a pinned copy. Do not fetch it at runtime — the point of a version is
that it does not move under you. Verify what you vendored against
`MANIFEST.json`; it digests every file in the bundle except itself and this README.

**`payload.schema.json` is a PRODUCER contract.** A document the engine
exported validates against it, and a document that validates can be imported.
The converse does not hold: the engine's importer also accepts missing keys,
retired payload-1.x field names and out-of-range numbers, coercing each. A
legacy payload is therefore rejected by this schema on purpose.

**The axis registry's predicates are not published.** `gated` and
`conditional` record only THAT an axis or option is filtered by tooth or render
context. A gated axis missing from a tooth record may mean "not charted" or "did
not apply to this tooth" — never assume the former.

**Geometry is flattened, paint is not.** Curves became polylines within
`flattenTolerance` template units and `transform` matrices are baked into the
coordinates, so a consumer needs only a polygon primitive. Colours are published
as the engine's own `var(--odon-*, #fallback)` theme tokens, and gradient fills
keep their `url(#id)` reference with the gradient under `paints`. Fill a
shape's several rings as ONE path under the nonzero rule, or holes stop being
holes; a ring with `"closed": false` is a stroke and must not be closed.

## Known defects in the conformance fixtures

`conformance/roundtrip-golden.json` contains a tooth key `"50"`, which is not
an FDI number: the fixture generator keys its sample by counting up from 11 and
runs past the FDI range. The engine only ever keys real teeth, and its importer
iterates the 32 FDI numbers and ignores anything else — so a conformant reader
must ignore non-FDI keys rather than reject the document. Treat that key as a
test of exactly that, not as part of the contract.

## Reporting

Issues against the contract belong in the engine repository:
https://github.com/ZoliQua/React-Advanced-Odontogram/issues
