# odontogram 0.0.0.9000

First development version. Nothing is released yet and no function is stable.

* `write_redcap()` and `redcap_dictionary()` export a cohort as the
  **person-level dataset a REDCap project imports** -- one row per patient, one
  column per index -- together with the data dictionary defining the
  instrument. The seventeen dictionary columns and their order come from a real
  REDCap export, not from documentation about one, and are pinned as literals
  by a test.
  Person level is the deliberate level. REDCap records a participant; exporting
  teeth would need a repeating instrument whose design depends on how the
  project was built. It is also the level at which the clustering
  `design_effect()` measures does not arise, so an ordinary test on these
  columns is sound.
  The dictionary's column set is version-dependent -- newer REDCap releases add
  an eighteenth, `Field Annotation` -- so `extra_columns` appends what an
  instance needs and the help page says the authoritative header is the
  dictionary that instance exports.
  Nothing is rounded, because a caller can round a number and cannot un-round
  one. An index that could not be computed is an empty cell, never a zero.
  `case$patientName` and `case$patientDob` are not exported, and no field is
  marked in REDCap's `Identifier?` column, because nothing exported identifies
  anyone.

* `write_omop()` exports a cohort as the **OMOP Common Data Model v5.4**
  `PERSON` and `MEASUREMENT` tables, for the cohort studies and federated
  networks built on that model. Every column name and its order is read from
  OHDSI's own machine-readable field list, and pinned by a test as a literal,
  so a renamed column fails here and not in somebody's database.
  Three things it refuses to fake. Every `*_concept_id` is 0, the CDM's own
  value for "no matching concept": mapping LOINC to standard concepts needs the
  OHDSI vocabulary, which this package does not ship and will not approximate,
  and `unmapped` lists exactly what needs it. `measurement_date` is required by
  the CDM and is taken from `case$examDate` or an argument -- never from
  today's date, which would move every historical examination to the day of the
  export. And `case$patientName` is written nowhere, while `patientDob` is
  reduced to the year `PERSON` asks for, with the day and month left empty
  although the CDM has columns for them.
  One finding worth stating: **MEASUREMENT in v5.4 has no anatomic-site
  column**, so there is nowhere in the model to record that a probing depth
  belongs to one site of one tooth. The detail goes into
  `measurement_source_value` as `"<LOINC>|<tooth>|<site>"`, the convention ETL
  work uses, and comes back relationally in a `sites` frame that is explicitly
  not a CDM table.

* `write_fhir(profile = "dental-data-exchange")` asserts the **Dental Finding
  profile** of the HL7 FHIR Implementation Guide: Dental Data Exchange,
  Release 1 - US Realm (STU 1, 1.0.0, FHIR 4.0.1) on every Observation, and
  adds the `dental` category coding that profile fixes. Until now the package
  wrote generic R4 with no `meta.profile` at all, so "FHIR-compatible" was a
  sentence in the README rather than anything a validator could check.
  It stays **off by default**, because naming a profile is claiming to satisfy
  every one of its requirements. What is met is verified: the category coding,
  and the profile's required LOINC binding on `Observation.code`, which this
  package already satisfied. What is not is stated on the help page -- the
  bundle has not been validated against the published StructureDefinition, and
  nine must-support elements are unchecked.
  Condition and ServiceRequest are left alone. The IG names profiles for both,
  but their canonical URLs were not read from the IG, and they are not
  constructed from the URL pattern of the one that was.

* `read_nhanes()` reads the **NHANES periodontal examination files** into one
  chart per participant, so every index, drawing and clustered model here can
  run on a national sample instead of one clinic's records. `nhanes_teeth()`
  ships the universal-to-FDI mapping, read off the codebook's own tooth labels
  rather than assumed.
  Attachment level is taken from the file's own `LA` and the gingival margin is
  set to `LA - PC`, so `cal = pd + gm` reproduces NHANES exactly. This is on
  purpose: the codebook gives the subtraction one way for most sites and the
  other way for the distal ones, and this package is in no position to decide
  which is the typo. So it reproduces the file and reports, per site letter,
  how often `LA` disagrees with `PC - CJ` -- the anomaly comes back as counted
  data, not as a guess.
  One incompatibility has no clean answer and is handed to the caller: the
  payload schema gives `pd` a minimum of 1 mm and NHANES records 0. Dropping
  the site turns a measured healthy site into an unexamined one; writing 1 mm
  invents a millimetre. `zero_depth` chooses, the default is the one that
  cannot be mistaken for a measurement, and the count is reported either way.
  Survey weights are **not** applied, by `read_nhanes()` or by any index here.
  Nor are the examination-status codes: which participants belong in an
  analysis is the analyst's decision, so the status columns come back beside
  the charts instead of being acted on.
  `inst/extdata/nhanes-perio-synthetic.xpt` is a **synthetic** three-row
  transport file -- invented values in the documented naming convention, not
  NHANES data. The reader has been tested against it and against the codebooks;
  it has not been run on a released NHANES cycle.

* `design_effect()` and `sample_size_clustered()` put a number on the problem
  `odontogram_model()` exists to solve. The first reports how many independent
  observations a cohort's teeth, surfaces or sites are actually worth -- the
  within-mouth correlation, Kish's design effect and the effective sample size.
  The second turns that correlation into the patient count a study needs, which
  at site level is routinely several times the naive one.
  Three honesty constraints are built in. The correlation uses the
  analysis-of-variance `m0` for unequal mouths rather than the arithmetic mean,
  and a test pins the difference. A negative variance component is reported as
  `icc = 0` with the untruncated estimate beside it, so the truncation is
  visible. Required counts round up, never to nearest: rounding 9.1 patients
  down to 9 is a study short of its own calculation. The design effect returned
  is a floor, because unequal mouth sizes only ever raise it.

* `extent_severity_index()` computes the two scores of Carlos, Wolfe and
  Kingman (1986): how much of the mouth has lost attachment, and how much the
  affected part has lost. A single score cannot tell a little loss everywhere
  from severe loss in one place, which is why the index is a pair.
  Severity is `NA`, not zero, in a mouth with no affected site: the mean has no
  terms. Extent in that same mouth is a real zero, because sites were examined
  and none was affected. The threshold is strict -- loss GREATER than 1 mm --
  and is an argument, because the primary abstract states the half-mouth
  protocol but not the cut, which rests on secondary descriptions.
  The original 14-site half-mouth reduction is not applied: it governs what an
  examiner collects, not how a record is scored. Compose it with
  `partial_mouth()` for numbers comparable with the published index.

* `partial_mouth()` applies a **published partial-mouth recording protocol** to
  a full-mouth chart and returns the chart that protocol would have produced,
  alongside what the restriction cost: means, extent scores, the bias and the
  relative bias against the mouth that is actually known. Six protocols ship as
  data in `partial_mouth_protocols()` -- the Ramfjord index teeth in their
  original four-surface and reduced two-site forms, NHANES 1999-2004, the
  NHANES 2009-2014 full-mouth examination, a six-site half-mouth and the WHO
  index teeth. Because the result is a chart, every index in the package can be
  recomputed on it and compared with itself.
  Only the `perio` block is restricted: a partial-mouth protocol governs the
  periodontal examination, so caries, restorations and tooth status carry over
  untouched, and a tooth outside the protocol reads as unexamined rather than
  as healthy. The randomised protocols draw their quadrant pair with `sample()`
  and always report the pair they drew.
  One source conflict is **resolved in the open**: Beltran-Aguilar et al. name
  the maxillary left central incisor among the Ramfjord teeth and number it 11,
  which is the right one. The package follows the name, because the set is
  diagonal and 21 completes that diagonal while 11 breaks it, and a test pins
  the decision.

* The package Description **claimed the periodontal inflamed surface area**
  before the index existed. No `R/` or `man/` file ever mentioned it. The claim
  is removed, and `?odontogram-package` now carries a section naming every
  index this package deliberately does not compute, in the three categories
  that matter: the chart holds no input for it (Smith & Knight TWI, BEWE,
  Dean's and Thylstrup-Fejerskov fluorosis, the Dental Aesthetic Index), no
  source this package may read publishes its coefficients (PISA and PESA), or
  the source itself withdrew it (the WHO per-tooth treatment-need codes and the
  calculus criterion). Fluorosis and the DAI are WHO survey components, so they
  are recorded as gaps in survey coverage waiting on the engine's
  specification, not as indices held to be out of scope.

* `run_demo()` launches a **`shiny` demonstration** (`inst/shiny/demo/app.R`):
  it reads one of the bundled records or a file of your own, draws the chart
  and the periodontal chart, and shows what every index makes of the same
  mouth. It computes nothing of its own -- each figure is an exported
  function's return value -- so a wrong number there is a wrong number in the
  package. `shiny` is a suggested dependency; nothing else needs it.
  Two things the viewer refuses to do, because both would turn a reading
  failure into a clinical finding: it decides from the document itself whether
  a file is a payload or a FHIR bundle, rather than letting
  `read_odontogram()` parse a bundle into a chart with no teeth and report
  `NA` everywhere; and it refuses a chart that carries no teeth at all instead
  of displaying it as an unexamined mouth. `NA` is printed as `NA` and is
  never rendered as a zero.

* Four **vignettes**, each built from shipped example data rather than from
  snippets that cannot be run: `introduction` (the chart, the three tidy views,
  the caries indices), `periodontics` (the site level, clinical attachment
  level, the 2017 classification), `cohort-analysis` (prevalence, the shape of
  a caries distribution, clustering) and `interop-fhir` (the same chart as a
  FHIR R4 bundle).
* `inst/extdata/` ships three example documents. `restored-mouth.json` is
  composed but **schema-validated against the published schema** before it is
  written; `periodontal-record.json` is the engine's own `perio-staged`
  conformance fixture, so the periodontal vignette stages output the engine
  actually produced rather than a mouth assembled to stage nicely; and
  `periodontal-record-fhir.json` is generated by `write_fhir()` from that
  payload and round-tripped back through `read_fhir()` with a site-level
  identity assertion. `data-raw/make-extdata.R` regenerates all three and
  refuses to write one that does not validate.
* The cohort vignette documents a trap found while writing it, because the
  first draft fell into it: a caries SET that is absent yields `NA` for every
  member, so a cohort charted only by exception produces a model frame in which
  every observation is `TRUE` and every caries-free patient has silently
  vanished -- 95 observations from 21 of 50 patients, with no variation left to
  explain and no error raised. Charting the negative finding gives 1600
  observations from all 50. Nothing in the package changed; the documentation
  now says which of the two a reader has.
* `cpi_sextants()` scores the WHO Community Periodontal Index over the six
  sextants, reading every tooth in each.
* **It stops at the codes and does not map them to treatment needs, although
  the index's own name carries "of Treatment Needs".** Two reasons, and the
  second is the real one. The descriptions of that mapping that could be read
  contradict each other -- one source gives TN 1 as "a code of 1 or higher"
  and TN 2 as "a code of 2 or higher", which overlap, and places code 3 in a
  TN 2 sub-category its own summary table does not have. But the primary
  source settles it: **WHO has withdrawn the mapping.** The 2013 manual states
  that recording specific dental treatment needs for individual teeth is no
  longer recommended, and its periodontal chapter carries no TN table at all.
  A TN column would revive a withdrawn index rather than reconstruct a current
  one. The codes are returned, so a caller reproducing a pre-1997 survey that
  carries its own mapping can apply it.
* **WHO's substitution rule is applied, and flagged.** Where a sextant
  qualifies for examination but holds no index tooth, the 2013 manual says all
  the teeth present in that sextant are examined and the highest score is
  recorded for it. An earlier revision of this package returned `NA` there,
  because the rule could not be confirmed from a source that states it; the
  manual states it. The new `substituted` column marks every sextant read
  under the rule, because such a sextant was scored differently from its
  neighbours and a reader comparing rows should see that rather than infer it.
  Substitution does not rescue an excluded sextant -- it needs one that
  *qualifies* -- and the paired posterior molars get no replacement, so a
  sextant still holding one of its index molars is read from that molar alone.
* **Three recording protocols**, via `teeth`: `"all"` reads every tooth in the
  sextant, `"index"` the ten epidemiological index teeth, `"index-under-20"`
  the six recommended below age 20. The lists came from the index's own
  author rather than from a secondary source -- Ainamo, Nordblad & Kallio
  (1984) name both sets outright while working out how to apply CPITN under
  20, and the semicolons in their "(17, 16; 11; 26, 27; 37, 36; 31; 46, 47)"
  are the sextant grouping. That paper also gives the *reason* for the shorter
  set, which matters more than the list: false pockets around erupting teeth,
  "most frequent around mandibular and maxillary second molars" at 12 and 17.
  **The ten are now confirmed by a second, independent source:** WHO's 2013
  manual draws them in its Fig. 7 as 17/16, 11, 26/27 above and 47/46, 31,
  36/37 below -- tooth for tooth what Ainamo named thirty years earlier. The
  six-tooth set is not in that manual and still rests on Ainamo 1984 alone.
  Restricting the analysis to index teeth is WHO's own recommendation for
  comparing against surveys that used former versions of the CPI system, not
  a convenience added here.
* **One rule in this file is weaker than it was thought to be, and says so.**
  The sextant-exclusion threshold -- fewer than two teeth means X -- is not in
  the 2013 manual. That manual uses the phrase "qualifying for examination"
  exactly once, inside the substitution rule, and never defines what qualifies
  a sextant. The threshold is kept, because the alternative is scoring a lone
  tooth as a whole sextant, but it is now the one rule in `cpi_sextants()`
  resting on secondary descriptions alone, and the source comment marks it.
* **Code 2 is a historical criterion, and is documented as one.** WHO removed
  calculus from the index in 2013, stating that it is not a disease per se.
  The code stays because `cpi_sextants()` implements the original index, but
  a caller working to the modern reading can ignore it.
* `cpi_modified()` and `cpi_attachment_loss()` implement **what the 2013
  manual replaced the sextant index with**, and they are deliberately not the
  same function. The 5th edition splits periodontal status into three
  measurements on three scales: gingival bleeding per tooth (0-1), pocket
  depth per tooth (0-2) and loss of attachment per sextant (0-4, read from
  the index teeth). `cpi_modified()` returns the first two, one row per tooth
  position; `cpi_attachment_loss()` returns the third.
* **The two CPI generations never share a column, and a test enforces it.** A
  2013 code 2 is a pocket of 6 mm or more; a 1982 code 2 is calculus. On the
  same mouth a 6 mm pocket is a `4` under `cpi_sextants()` and a `2` under
  `cpi_modified()` -- the smaller number being the worse finding. A tooth with
  calculus and a healthy sulcus is a `2` under the old index and health under
  the new one. Both contrasts are asserted, in both directions.
* **Attachment loss is banded to the probe, not measured.** The codes are
  0-3 mm, 4-5, 6-8, 9-11 and 12 or more, which are ring positions on the WHO
  probe rather than millimetre thresholds; this package stores millimetres, so
  the bands are the published figures applied to a different kind of reading.
  Attachment level is `pd + gm`, so 3 mm of pocket over 3 mm of recession is a
  code 2 while the pocket alone would not score at all.
* **Third molars are in by default for the 2013 functions and out for the
  1982 one.** That inconsistency is the sources'. The 2013 assessment form
  rules a per-tooth grid running 18 through 28 and 48 through 38, and the
  manual writes the attachment-loss sextants out as 18-14 ... 44-48; the older
  index excludes third molars by its own rule. Harmonising the defaults would
  misreport one index or the other.
* **The WHO age rule is documented and not applied.** Neither pocket depth nor
  attachment loss is recorded below 15 years of age. That instruction governs
  what an examiner collects, not how a collected record is scored, so a chart
  carrying the readings is scored; blanking them would discard measurements to
  enforce a protocol already departed from. `chart$case$age` is where a caller
  building a survey dataset would read the age.
* The manual's score `9`, "tooth excluded", is **not produced**: it is an
  examiner's judgment that probing a particular tooth would not mean what it
  usually means, and nothing in this document records such a judgment.
* **The protocols are not interchangeable and the gap is large.** Against a
  full-mouth reference, index-tooth recording underestimated moderate-to-
  severe periodontitis by about 20% and severe periodontitis by about 60%.
  `"all"` is the default because this document records full-mouth probing and
  because it is where WHO went: the 2013 manual "introduced the full mouth
  examination to assess probing depth (PD), while maintaining the use of six
  sextants for the clinical attachment loss (CAL) examination".
* The exclusion rule counts the teeth in the sextant; the protocol decides
  which of them is read. A sextant can qualify for examination and still hold
  no index tooth, and that returns `code = NA` with `teeth_scored = 0`.
  Secondary accounts say the remaining teeth are examined instead; that
  substitution rule could not be confirmed, so it is not applied -- falling
  back to a different protocol without saying so would put two protocols in
  one column.
* A scorable sextant that nobody probed returns `code = NA`, not 0, and
  `excluded` keeps the index's own X apart from it: excluded means the index
  says not to score the sextant, `NA` means it says to score it and the chart
  does not say how. A sextant with calculus recorded and no probing is known
  to be at least a 2 and might be a 3 or a 4, so it returns `NA` with
  `calculus = TRUE` rather than either bound.
* **A sixth definition of "present".** CPI counts erupted natural teeth, which
  is neither the periodontal rule nor any of the four in the occlusion file.
  An extraction socket and an unerupted tooth are *present positions* to the
  2017 extent denominator and are not countable here, because neither holds a
  tooth to probe. An implant is excluded for the opposite reason: it is
  present and does have a probeable sulcus, which is why it must not be scored
  with CPI thresholds -- `peri_implant_status()` exists for that. Each
  presence test asserts the CPI answer *and* contrasts it with
  `present_teeth()`, so a test cannot pass by reusing the wrong rule.
* Two limits are stated rather than papered over: code 2 means calculus,
  because no other plaque-retentive factor is recorded anywhere in the
  document, and the millimetre thresholds are a reconstruction of a banded
  probe the original reads by eye.
* Seven mutations -- scoring an unprobed sextant 0, letting calculus outrank a
  pocket, reusing the periodontal presence rule, scoring implants, moving the
  code-4 threshold, excluding only wholly edentulous sextants, and putting
  third molars in scope -- fail 4, 1, 12, 1, 2, 5 and 10 tests.

* Four indices of occlusal function and partial edentulism, all read from
  tooth presence alone: `eichner_index()` (Eichner 1955), `occlusal_units()`
  (Käyser 1981), `functional_dentition()` and `kennedy_classification()`
  (Kennedy 1925, with Applegate's rules).
* **They need four different definitions of "present", and the difference is
  the substance rather than a detail.** Eichner's support zones count "occlusal
  contact of the existing natural teeth *or fixed prostheses*", so a bridge
  pontic supports a zone. The twenty-tooth functional-dentition criterion is
  explicitly *without prosthesis*, so the same pontic counts for nothing. Kayser
  counted natural occluding pairs. Kennedy classifies the edentulous arch, so a
  space stays a space whatever now stands in it. Collapsing these into one
  shared presence helper would make three of the four quietly wrong; the
  package's periodontal presence rule, where an extraction socket and an
  unerupted tooth are *present* positions, is a fifth definition again and none
  of these may use it. Each function states its own and says why.
* `occlusal_units()` keeps Kayser's **weighting**: a pair of occluding premolars
  is one unit and a pair of occluding molars is two, so a complete dentition
  without third molars has twelve. An unweighted count of occluding pairs
  reports eight for the same mouth and understates exactly the teeth that chew;
  Kayser's four-unit and six-unit findings are not comparable with it.
* None of them claims an occlusal contact it cannot see. The document records
  no contact with the antagonist -- `contactMesial` and `contactDistal` are
  proximal contacts between neighbours -- so a pair is counted when both
  positions hold a tooth, which is the operational definition epidemiology uses
  and is documented as such.
* `kennedy_classification()` applies Applegate's rules 5 to 8, which are
  geometry, and says plainly that rules 1 to 4 are not: they turn on whether a
  tooth will be extracted, replaced or used as an abutment, and a chart records
  a mouth rather than a treatment plan. Rule 1 is handed back to the caller --
  classify the chart of the intended end state, which is what the engine's plan
  chart is -- and rules 2 and 4 are approximated by `third_molars`.
* A bare implant, or one carrying a healing abutment or an overdenture
  attachment, is not occlusal support: it is not loaded and meets no antagonist,
  and Eichner's definition says *fixed* prostheses.
* Four mutations of the implementation -- dropping the molar weighting, letting
  prostheses count as natural teeth, letting a Class IV arch carry
  modifications, and treating a bare implant as support -- fail 7, 2, 1 and 2
  tests respectively.
* **`dmft()`, `dmfs()`, `treatment_need()` and `care_index()` gained a
  diagnostic `threshold`, and it changes numbers.** WHO scores a tooth as
  decayed at the cavitation threshold; the chart records ICDAS II, whose whole
  purpose is to capture the stages before that. Until now every charted lesion
  counted as decay whatever its score -- `cariesSeverity` was not read at all --
  so a mouth whose every lesion was an initial enamel change reported a DMFT of
  4 where WHO's own criterion gives 0, and a treatment need of 12.5% of the
  dentition where there was nothing to fill. The default is now `"cavitated"`
  (ICDAS 3 and up); `"dentine"` (ICDAS 4 and up), `"any"` and an explicit ICDAS
  cut are the alternatives. No preset is named `"who"`: WHO's wording reads onto
  both of the first two and the literature maps it both ways, so naming one of
  them after WHO would settle a question this package has no standing to settle.
* The threshold is applied where a tooth is **scored**, not subtracted from `D`
  afterwards. A tooth whose only lesion falls below the cut is `F` if it carries
  a restoration and sound if it does not -- which is what WHO would score it.
  Subtracting afterwards would leave it as neither.
* Two lesions a depth threshold cannot judge are counted and reported instead of
  being folded in silently. A lesion with **no severity recorded** is not an
  ICDAS 0 -- ICDAS 0 is a sound surface and this one was charted as carious --
  so it counts, and the new `D_unscored` says how many teeth rest on that alone.
  When `D_unscored` equals `D` the threshold decided nothing, which is the
  difference between a WHO-comparable number and a coincidence. A lesion on a
  **filled** surface is recurrent caries, where the stored severity is a CARS
  activity grade and not a depth -- the published schema says so -- so it counts
  at every threshold.
* The existing caries tests all passed before and after this change, which is
  the point: not one of their fixtures scores severity, so every one takes the
  unscored path and the suite was blind to the threshold entirely. Eleven new
  tests cover it, and reverting the implementation fails ten of them.
* The repository is now `ZoliQua/R-Odontogram` (it was `ZoliQua/odontogram`),
  so its name says which of several odontogram repositories it is. **The R
  package is still named `odontogram`** -- that is what `library()` loads and
  what the CRAN namespace would reserve; only the repository moved, and GitHub
  redirects the old address. `remotes::install_github()` should use the new
  name. The reference site is published at
  <https://zoliqua.github.io/R-Odontogram/>.
* `CITATION.cff` cites the package and, as a `references` entry, the engine
  whose specification it consumes -- with the engine's Zenodo concept DOI, and
  deliberately none of its own: nothing here is released or archived yet, and a
  borrowed identifier resolves to the wrong artifact. Validated against the CFF
  1.2.0 schema.
* A `_pkgdown.yml` reference index covers every exported topic, grouped by what
  the function is for rather than by which file it lives in. `pkgdown` is not a
  dependency -- the site is built in CI.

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
