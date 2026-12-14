# odontogram 0.0.0.9000

First development version. Nothing is released yet and no function is stable.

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
* `tools/vendor-spec.R` is the only thing that writes `inst/spec/`. The tooth
  geometry and the FHIR package's hidden content index are recorded there as
  deliberate omissions, with reasons.
* `.gitattributes` pins `inst/spec/**` to `-text`, so git never converts the
  line endings of bytes that are digested. Without it the integrity check fails
  on any platform that checks out CRLF.
