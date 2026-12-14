# Security Policy

## Supported versions

`odontogram` is an R package. Security fixes land on the latest released
version; older versions may receive a fix at the maintainer's discretion, so
please move to the newest release when you can.

Because this package consumes a **vendored specification release** from
[React Advanced Odontogram](https://github.com/ZoliQua/React-Advanced-Odontogram),
a problem in the clinical vocabulary, the document schema or the conformance
fixtures may belong there rather than here. Report it in whichever repository
you found it; we will move it if it belongs to the other one.

## Reporting a vulnerability

Please do not open a public issue for a security problem.

Report it privately through GitHub. Open the repository Security tab and choose
"Report a vulnerability" to file a private advisory, or contact the maintainer
[@ZoliQua](https://github.com/ZoliQua) directly. Please include enough detail to
reproduce the issue, the affected version, and the impact as you understand it.

## What to expect

- We aim to acknowledge a report within a few days.
- We will investigate, keep you informed, and agree a disclosure timeline with
  you.
- Once a fix is out, we are glad to credit you for the discovery unless you
  would rather stay anonymous.

## Scope

This package reads clinical documents it did not write: engine JSON payloads and
HL7 FHIR R4 bundles, both of which may come from an untrusted source. Reports
about **input handling** are therefore the most valuable kind — a malformed or
hostile payload that crashes the session, exhausts memory, is silently accepted
as valid, or causes a chart to be read as something other than what it says.

The package performs no network access and writes nothing outside the paths you
give it.

## Clinical safety is not a vulnerability class here

A wrong index value, a misread axis or a staging disagreement with the engine is
a **bug**, and an important one — please open a normal public issue with a
reproducible chart, so it can be fixed in the open and covered by a conformance
test.
