# Contributing

Thank you for thinking about contributing to `odontogram`. Bug reports, fixes,
new indices, documentation, vignettes and test vectors from the literature are
all welcome, and every contributor is credited in `DESCRIPTION` and in the
release notes.

## Getting set up

This is an R package. R **4.1 or newer** is required (the package uses the
native `|>` pipe and the lambda shorthand).

```r
install.packages(c("devtools", "testthat", "roxygen2"))
devtools::load_all()     # load the package from source
devtools::document()     # regenerate man/ and NAMESPACE from roxygen comments
devtools::test()         # run the test suite
devtools::check()        # R CMD check, the gate for every pull request
```

`R CMD check --as-cran` with **zero errors, warnings and notes** is the
standard. A note you cannot remove needs an explanation in the pull request.

## The one rule that is specific to this project

**The clinical contract is not defined here.** The axis vocabulary, the document
schema, the terminology and the behavioural conformance vectors come from
[React Advanced Odontogram](https://github.com/ZoliQua/React-Advanced-Odontogram),
are pinned by version, and are vendored under `inst/spec/`.

Therefore:

- **Never hand-edit anything under `inst/spec/`.** It is a verbatim copy of a
  published spec release. Changing it makes this package agree with a document
  that does not exist.
- A clinical axis, an enum value, a bound or a label is **data**, not R code.
  Read it from the spec; do not retype it into an R vector. If you catch
  yourself writing out a value set by hand, that is the bug.
- If the clinical contract itself is wrong, the fix belongs in the engine
  repository. Open the issue there, and then bump the pinned spec version here.
- If the two implementations disagree, that is **always** worth a conformance
  test, whichever side turns out to be right.
- `.gitattributes` marks `inst/spec/**` as `-text`. Those bytes are digested, so
  any end-of-line conversion breaks the integrity check — which is what happened
  on the Windows runner the first time the spec was vendored. Do not remove it,
  and do not make `verify_spec()` normalise line endings instead: the digest is
  of the published bytes, and a check that hashes something else checks nothing.

## Before you open a pull request

- Keep changes small and focused. One topic per pull request is much easier to
  review.
- Run `devtools::document()`, `devtools::test()` and `devtools::check()`. They
  should all pass.
- Add or update tests for anything you change. The conformance tests under
  `tests/testthat/test-conformance-*.R` must stay green — they are the whole
  argument for this architecture.
- Document every exported function with roxygen, and regenerate `man/`. Never
  hand-edit an `.Rd` file.

## Adding an index

Every index in this package carries the same four things, and a pull request
without all four will be asked for them:

1. **A citation** to the publication that defines it, on the Rd page, in the
   form the clinical literature uses.
2. **A test vector from the source publication** where the paper publishes a
   worked example. Where it does not, say so in the test and explain where your
   expected value comes from.
3. **An explicit `NA` policy for a partial mouth.** Silently treating an
   uncharted tooth as sound is the standard failure mode of index software, and
   it is not acceptable here. Absence means "not charted", never zero.
4. **A documented default for any contested threshold**, exposed as an argument
   rather than hard-coded — the way `tooth` does for `decayed_codes`.

If the payload cannot represent what the index needs, the index is **blocked**,
not approximated. See section 6b of
[`docs/odontogram-r-package-plan.md`](docs/odontogram-r-package-plan.md): an
index that quietly guesses at missing data is worse than an index that is
honestly absent.

## Style

- Follow the patterns already in the surrounding code.
- Prefer explicit, readable logic over clever shortcuts.
- **Keep `Imports` small, and add nothing that needs a system library.** This is
  why the tooth geometry is vendored as flattened polygon data and drawn with
  `grid` — so that a clinical chart needs no `V8`, no `librsvg` and no
  `grImport2`. Statistical modelling helpers belong in `Suggests`.
- No silent failure paths. A chart that cannot be read raises an error that says
  which tooth, which field and what was wrong with it.

## Documentation

Updating the docs is part of the change, not an afterthought. Update `NEWS.md`,
the Rd pages and the affected vignette in the same pull request.

## Credit

When your pull request is merged you are added to the `Authors@R` field in
`DESCRIPTION` with the appropriate role, and to the release notes. If we miss
you, please say so and we will put it right.
