# Ship structure reference and elastic buckling study

The current extension supplies explicit synthetic material and corrosion inputs,
an independently checked elastic plate reference, and saved-result lookup.
Finite rectangular plates use integer buckling modes rather than the earlier
constant-coefficient approximation. Every engineering minimum remaining thickness
stays **NOT_EVALUATED**: elastic buckling alone supplies no renewal or asset FFS
acceptance. Manufacturer data and existing numerical evidence remain unchanged.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 1 | 2026-10-22 | Add sourced elastic references and exact saved lookup to distinguish mathematical crossings from engineering thickness requirements. Preserve earlier study evidence below. |

## Current extension: three bounded slices

1. **Reference inputs.**
   `data/ship_structure_reference/elastic_reference.schema.json` requires metric
   units, geometry basis, axes, explicit material constants and condition,
   source relationships, editions, retrieval dates, rights and catalog identities.
   Unknown catalog identities carry reasons. No central catalog was available
   for this extension, so no existing source ID is inferred or replaced.
   `elastic_reference_inputs.json` contains authored synthetic geometry and
   material values, with equation source pointers only. These values describe
   neither a marine steel grade nor a manufacturer supply or stock combination.
   `data/aisc_shapes.yaml` remains the existing section database; it is not copied.
2. **Elastic references.**
   Full-field uniform plate thinning is computed at fixed longitudinal stress.
   All four edges must be simply supported, with free transverse in-plane
   expansion. Web and flange losses are separate inputs; stiffened-panel,
   embedded local-loss, clamped, fixed-force, transverse-load and shear cases
   return INAPPLICABLE. No local-patch support or conservatism claim is adopted.
3. **Saved minimum-thickness view.**
   Controls cover structure, profile, span, breadth, material, stresses, support,
   loss model, load basis and each loss component. They retrieve only saved
   combinations; missing combinations return UNCOMPUTED. Engineering minima
   remain null, while a supported analytical case exposes an explicitly named
   `elastic_reference_crossing_mm`. Its validity is limited to the ideal elastic
   equations, without safety factors, yielding, imperfections or rule compliance.
   No interpolation or calculation occurs in either lookup interface.

## Equations and sources

Sources were opened on 2026-10-22. Only authored metadata and synthetic input
fixtures are published; source originals and extracted tables are not included.
Class-rule editions and clause qualification remain metadata-only.

- [MIT OpenCourseWare, 2.080J Structural Mechanics, Fall 2013, Lecture 4](https://ocw.mit.edu/courses/2-080j-structural-mechanics-fall-2013/resources/mit2_080jf13_lecture4/),
  Eq. 4.60: plate rigidity `D = E t^3 / [12 (1 - nu^2)]`.
  Eqs. 4.14 and 4.16 give positive bulk and shear moduli for `-1 < nu < 0.5`.
- [MIT OpenCourseWare, 2.080J Structural Mechanics, Fall 2013, Lecture 11](https://ocw.mit.edu/courses/2-080j-structural-mechanics-fall-2013/resources/mit2_080jf13_lecture11/),
  Section 11.1: free transverse expansion and uniform longitudinal compression.
  Eqs. 11.15–11.17: `Ncr = k pi^2 D / b^2`,
  `k = (m b/a + a/(m b))^2`, with transverse mode `n=1`.
  The continuous minimum occurs at `m=a/b`; the exact positive integer minimum
  is among the floor and ceiling of that ratio, bounded below by one half-wave.
  For a square, `m=1` and `k=4`.
- Combining these gives `sigma_cr = k pi^2 E (t/b)^2 / [12 (1 - nu^2)]`.
  Consequently, uniform thinning retains `(t_remaining/t_initial)^2` of the
  elastic stress capacity. At fixed imposed stress, algebraic inversion gives
  `t_crossing = t_initial sqrt(sigma_x / sigma_cr_initial)`.
  This is an eigenvalue crossing, with no engineering acceptance criterion.

The existing square-plate kernel is reused. The earlier structural-analysis
plate route uses `k=4` for every aspect ratio at least one; that is not the exact
finite-rectangle expression. Its ignored boundary-condition and transverse-stress
inputs are not used in the new reference route. Panel validation establishes
selected intermediate quantities, not arbitrary corrosion thresholds. Existing
panel and local-loss algorithms are read-only in this extension.

## Worked synthetic example

All geometry, stress and material numbers in this example are authored inputs,
not extracted material properties or acceptance limits. Consider a square plate
with span and breadth 100.0 mm, initial thickness 2.0 mm, fixed compression
10.0 MPa, `E=120000.0 MPa` and `nu=0.0`. Supports and loading are as specified
above, with zero web/flange loss, shear and transverse stress.

From the cited equations, `D=10000 t^3` and `sigma_cr=4 pi^2 t^2` in MPa
when thickness is in mm. These hand calculations supply the test expectations.
Display values below are rounded; calculations use unrounded values.

| Plate loss (mm) | Remaining thickness (mm) | Elastic critical stress (MPa) | Retained elastic capacity (%) |
| --- | --- | --- | --- |
| 0.0 | 2.0 | 157.9 | 100.0 |
| 1.0 | 1.0 | 39.5 | 25.0 |
| 1.5 | 0.5 | 9.9 | 6.2 |

The algebraic elastic crossing is `sqrt(10/(4 pi^2))`, shown as 0.5 mm at
one decimal place. Engineering minimum thickness remains NOT_EVALUATED even
when a reference eigenvalue exceeds the imposed stress.
For a rectangle with span 150.0 mm, breadth 100.0 mm and remaining thickness
1.0 mm, compare `m=1` (`k=169/36`) and `m=2` (`k=625/144`). The second mode
governs and gives 42.8 MPa. This independently checks finite-mode selection.
Changing only the synthetic Poisson ratio to 0.3 in the square case divides the
critical stress by 0.91, giving 43.4 MPa at remaining thickness 1.0 mm.

## Reproduce and inspect saved results

Set `STUDY_OUTPUT` to a new, external scratch directory. The command refuses to
replace a nonempty output directory. It computes only the nine explicit fixture
cases; no automatic parameter grid or solver is started.

```sh
PYTHONPATH=src uv run --no-project --with numpy --with jsonschema python \
  scripts/studies/ship_plate_buckling.py \
  --reference-input data/ship_structure_reference/elastic_reference_inputs.json \
  --output "$STUDY_OUTPUT"
```

The bundle contains `reference.json`, a standalone `lookup.html`, and a manifest
with input, result, view and algorithm digests, execution time, revision and dirty
state. The manifest labels the bundle an execution replica; private
The private data repository remains the numerical evidence authority. No archival or
publication of numerical outputs is claimed by this extension. The input fixture
is authored synthetic data, distinct from reusable solver results.

The saved view needs no service or calculation. To query JSON instead, save one
exact `case` object from `reference.json` to `SELECTION_FILE`, then run:

```sh
PYTHONPATH=src uv run --no-project --with numpy python \
  scripts/studies/ship_plate_buckling.py \
  --reference-lookup "$STUDY_OUTPUT/reference.json" --selection "$SELECTION_FILE"
```

The CLI checks the saved result digest before retrieval. Numeric controls may
use integer or floating representations; booleans and incomplete or extra
controls never match. An unsupported saved row retains its INAPPLICABLE status.
The standalone view displays numbers to one decimal place and clears a previous
row when a selection has no saved match.

## Qualification limits and later slices

Engineering thickness requirements, renewal margins, yield/plastic corrections,
material-temperature properties, thin-plate applicability, stiffener and girder
interaction, imperfections, lateral pressure and current rule clauses remain
NOT_EVALUATED. No values for these checks are inferred. A qualified panel method
must quantify plate, web and flange thinning separately. Local loss needs an
independently validated embedded-damage model before damage length or breadth
can affect any engineering minimum. Manufacturer rights, discrete stock,
delivery conditions and physical material-property evidence remain prerequisites
for an engineering database. These later slices are outside the analytical
reference qualification delivered here.

Independent second-provider plan and artifact review could not run: no approved
provider interface is available under the execution constraints. The analytical
hand checks and regressions are test evidence, not second-provider approval.
The earlier evidence below is retained as historical context.

---

Build on the existing structural-ffs source/domain catalogs, AISC shapes data, marine materials and plate/panel algorithms. Related #2202 and #1057; coordinated with pipe study #2287 and CP owner. User authorizes public-source research, structured database curation, ordinary calculations, independent review/tests and draft PRs; no heavy/licensed solver jobs, security/trust changes or certification.

Database first: retain source URL, issuer, edition/date (explicit unknown where unpublished), retrieved date, units, material/condition, shape/dimension constraints, section-property axes/basis, existing-source IDs and readiness/rights status. Preserve existing data/aisc_shapes.yaml instead of copying it. Distinguish manufacturer supply ranges from discrete stock availability and project geometry. Class standards remain metadata-only, no licensed originals or tables copied.

Audit/validate existing algorithms before generating research curves. Bound to supported geometry/loading. Existing local-patch algorithm's assumed supports and claim of conservatism require independent validation before local damage length/breadth can yield acceptance. Quantify uniform whole-field thinning and plate/stiffener loss separately; do not label buckling alone API579 or asset FFS acceptance.

Extend study to precomputed minimum remaining-thickness views. Structure/profile/span/breadth/material/stress/corrosion/support controls retrieve only already computed qualified combinations; missing/out-of-range/inapplicable values explicit. No automatic simulation.

Execution: isolated clone under task-9, branch study/ship-plate-profile-buckling. Owned: data/ship_structure_reference/, scripts/studies/ship_plate_buckling.py, tests/structural/test_ship_plate_study.py, docs/domains/plate-buckling/ship-structure-study.md. Readonly: source catalogs, AISC and existing algorithms. Forbidden: CP, asset_integrity shared helpers/registry row, client data, credentials/lockfiles. Shared catalog/discovery additions require owner coordination and separate claim.

Compute: existing Linux2 sim-worker route inspected; strict host-key probe failed. Never change trust. Lightweight fallback on current Windows host; no licensed or heavy FE run. Qualification limitations and evidence must be exposed. Persist solver outputs in the private data repository through existing ownership rules; temporary outputs are replicas. Source-specific rights unresolved records cannot be published as reusable extracted datasets. Continue permissible authored research metadata and synthetic computational fixtures.

Validate schema/units/provenance/unsupported cases and independently check elastic square-plate formula and thickness-squared scaling. Run existing panel tests; review plan/code independently and record unavailable providers explicitly. Draft PR only, no merge.

## Inventory and research checkpoint, 2026-10-06 UTC

Existing owner paths: source catalog and structural-ffs entry in the private knowledge base;
data/aisc_shapes.yaml (v15.0 header; inch units); models.MARINE_GRADES;
structural_analysis/buckling.py, panel_buckling.py, grillage_buckling.py;
plate_metal_loss_ffs.py; examples/workflows/plate-buckling; existing panel
validation record 2026-06-26. No general released report registry was established
in inspected paths; query_sources.json is a discovery surface, not a result store.
No CP, pipe helper, shared registry or client artifact was edited.

Local source_research.yml and catalog.yml contain factual manufacturer research
observations, deliberately excluded from this public draft while source-specific
rights and editions remain unresolved. Existing DataCatalog YAML format is reused;
live import is blocked in the existing environment by NumPy2/pyarrow14 incompatibility.
Plain YAML readback is verified; integrated catalog loading is not claimed.
The data README states minimum schema, coverage and gaps. No original PDF copied.

## Method audit and bounded calculation scope

Current DNV landing page gives edition 2023-09, while codes.DNV_RP_C201 identifies
2010. No current-edition clause compliance is established. The implementation
uses k=4 for a/b >=1 and Johnson-Ostenfeld inelastic correction. This is a model
approximation, not an exact finite-panel mode search or engineering qualification.

The plate routine ignores sigma_y and its boundary_conditions argument. The study
rejects transverse compression, shear, supports other than simply-supported,
unknown input keys, invalid/nonfinite values and unsupported profiles. Material
is fixed assumed AH36 (fy 355, E 206000 MPa, nu 0.3); FCA 0, gamma 1.15, fixed stress,
physical span/breadth, initial plate thickness 12 mm. Fixed force would raise local
stress as thickness falls and requires a separate study. Numerical floor 0.5 mm is
only an evaluation bound, never a practical remaining-thickness acceptance limit.

The local-patch wrapper creates supported edges at the damage boundary. This can
suppress parent-panel buckling modes and increase computed capacity for smaller
patches. Its claimed conservatism is not substantiated for embedded corrosion.
Damage length/breadth acceptance remains INAPPLICABLE; no API579 L1/L2 claim.
An independently benchmarked variable-thickness/support model is required before
local-damage thresholds. Such a model/FE job has not been executed or authorized.

Panel results are illustrative only: full effective plate width, one stiffener,
no lateral pressure, angle eccentricity, girder interaction or effective-width
reduction. Web loss is total uniform web-thickness deduction; flange dimensions
unchanged. Existing intermediates reproduce one tee example; that does not
validate arbitrary panel threshold crossings. Bulbs are not approximated as tees.

40 synthetic combinations: 8 plates and 32 flatbar/welded-tee panels; spans 600/1200,
breadths 400/600 mm, fixed compression 50/100 MPa, web deductions 0/1 mm for panels.
All are authored model cases, not stock products or actual bulkhead geometry.
Plain plate thresholds at b = 400 mm are 3.5147/4.9706 mm for 50/100 MPa; at b = 600 mm,
5.2721/7.4559 mm. Span invariance follows the k=4 approximation, not universal
structural behavior. Panel thresholds are not qualified engineering curves.

40 tests pass: 19 bounded adapter checks and 21 existing panel tests. Independent
elastic square-plate formula, t-squared elastic stress scaling, JO continuity,
threshold crossing, failed nominal, invalid inputs and exact lookup are covered.
No interpolation or runtime solver dispatch occurs in the Plotly lookup.
Separate structure/profile/span/breadth/stress/web-loss/loss-model controls select
saved rows only. Browser checks verified plain-plate display, uncomputed span 900,
inapplicable local damage and illustrative panel status. Material/support/FCA
remain fixed visibly; no arbitrary new parameter combination is computed.

## Execution, ownership and remaining gates

Execution used a Windows workstation, Python 3.11.15; exact host is in the private
owner manifest. The second Linux development workstation's registry identifies a
sim-worker, but strict SSH probe failed for absent trusted host key. Trust remains
unchanged. No GPU/licensed/heavy job ran. Lightweight Windows work was retained.

Numerical output owner: the private data repository, main (merged from branch
study/ship-plate-synthetic-results through PR 44), docs/reviews/ship-plate-study/. Temporary
ship-plate-results is an execution replica. manifest.json pins algorithm hashes,
workflow revision/dirty status, result digest, execution time and content-based
run identity. No client input or existing dataset/run identity is substituted.

Codex independent plan and artifact review identified ignored transverse stress,
imaginary patch supports, extra ignored inputs, thickness floor and run evidence;
adapter gates address these. Claude plan review approved with limitations and a
data-checkout persistence gate; checkout rebuilt sparse from main before writing.
Gemini unavailable: authentication missing. Provider settings were not changed.
Final Codex artifact review passes and independently reran 40 tests. Claude
artifact review approved with limitations; its minor input/evidence corrections
were applied and rereviewed by Codex. Source schema and source relationships pass;
schema is a staging contract, not a complete engineering readiness validator.
Result retention is verified in merged PR 44 in the private data repository, commit
95ddcd3a4ce34378309339e2a191484b372f0a98, owner-relative
docs/reviews/ship-plate-study/manifest.json. Run identity
ship-plate-synthetic-43aa52bfd6b78cc4; precomputed.json SHA256
43aa52bfd6b78cc42c01ce5550ddc1e4a16634d8a7a49ae0a7f59989c06b5c23.
The 95ddcd3, 4754b1c and d3cdde0 revisions cited in this study are original PR 44
commits, preserved through the merged PR and not ancestors of main. The same
owner-relative paths are on the main branch of the private data repository at
1722e55a49feb235b5e40eddd60ecbfb05ac958d with unchanged SHA256.
All nine remote evidence blobs match retained bytes; JSON and HTML digests match
the manifest. Published workflow 095312dd source blobs match the executed code
after Git line-ending normalization; exact executed byte hashes remain recorded.
Draft PR 2290 owns public methods/schema/tests; no merge or engineering acceptance.
This issue stays open for catalog rights/current-edition
audit, discrete stock coverage, qualified panel/local-damage thresholds and richer
independent lookup controls. No source catalog readiness or asset acceptance.

## Continuation: numerical evidence and local-loss diagnostics

The eight plate rows are **numerically verified screens of the implemented k=4
idealization**, not engineering-qualified cases. The exact screen is longitudinal
compression only, zero shear/transverse stress, actual simply-supported full-field
geometry, uniform loss, assumed AH36, E=206000 MPa, nu=0.3, fy=355 MPa, gamma=1.15,
FCA=0, nominal thickness 12 mm, and fixed applied stress 50/100 MPa. The eight rows
are the Cartesian product L = 600/1200 mm, b = 400/600 mm and stress 50/100. At every crossing,
gamma*sigma_x is 57.5 or 115 MPa, below fy/2=177.5 MPa, so the crossing lies on the
elastic branch. Independent solution:

`t_cross = b * sqrt(gamma*sigma_x * 12*(1-nu^2) / (4*pi^2*E))`.

This gives b = 400 mm: 3.5147/4.9706 mm and b = 600 mm: 5.2721/7.4559 mm, for either saved span.
The adapter independently checks this formula, thickness-squared scaling, JO
continuity, pass-side threshold crossing and explicit unsupported-input rejection.
The original 40-case result digest remains 43aa52bfd6b78cc42c01ce5550ddc1e4a16634d8a7a49ae0a7f59989c06b5c23.
The 32 panel rows have null minimum_remaining_thickness_mm because the combined
panel threshold has no equivalent independent benchmark; full effective width,
torsional restraint assumptions, mode switches and excluded pressure/interaction
remain unresolved. Their separate illustrative_threshold_mm must not be promoted.

A separate 18-row/54-point diagnostic now retrieves the **existing**
assess_plate_local_loss wrapper for patches 300/600/1200 mm long and 150/300/600 mm
wide, parent 1200x600x12 mm, stress 50/100 MPa, losses 0/4/8 mm. No new mechanics is
implemented. Every row explicitly has acceptance_status=inapplicable_unvalidated_local_patch
and null minimum_remaining_thickness_mm/maximum_accepted_loss_mm. Wrapper passes,
Level 2 framing, max acceptable loss and conservatism claims are not projected.
The data-only HTML compares the isolated artificially-supported patch response
with uniform thinning of the full parent; neither is an embedded-damage solution
or a proven bound. Missing saved patch combinations display UNCOMPUTED.

The full-sized patch reproduces uniform thinning, which verifies orchestration
only. At zero loss a smaller named patch already changes the returned utilization
although the physical parent is unchanged: parent modes are omitted. An elastic
limit check using parent 1200x600x2 mm and patch 600x300 mm gives patch utilization
one quarter of parent utilization. This is a reproducible failure of the wrapper
as a complete parent-panel assessment, not proof of a measured capacity benefit
or a general safety bound. Nine diagnostic tests pass, including the limiting
checks and invalid/nonfinite/oversized input rejection. The original 40 calculations
were not rerun or overwritten.

Local-damage acceptance requires a validated variable-thickness parent-field
method preserving real edge supports, damage location/shape, membrane-load
redistribution and governing global/local modes; independent limiting-case and
published/mesh-converged benchmarks; and a governing class-edition criterion.
The inspected ecosystem contains no such verified route. New heavy/licensed FE
jobs remain outside this authorization; additional ordinary wrapper runs cannot
resolve this missing model. Patch position and measured thickness map are also
required for any later project assessment. No asset inputs have been invented.

Source staging is extended to five sources, two supply records and four sections:
two equal-angle rows are sourced to British Steel's printed CEAD:ENG:072026
identifier with publisher x/y and principal u/v axes distinguished. Marine-grade
and actual heat certification are unknown; angle solver eccentricity qualification
is still absent. SSAB's inspected Delivery Conditions now resolves the previously
unknown typical product condition while keeping individual delivered condition
unknown. [Structured source pointers](../../../data/ship_structure_reference/source_metadata.yml)
provide discoverability without publishing the excluded numeric source records or
introducing a replacement registry. Existing corrugated_bulkhead.py was also found;
it is PRELIMINARY and requires a combined CSR benchmark, so remains outside this
flat-plate study. Flat-bar/rolled-tee stock matrices, plate width/length tables,
IACS governing edition, bulb axes and source-specific distribution rights remain
precise database gates.

Source verification flags `british-ea-120x120x8` as blocked for solver use
pending resolution because of a confirmed publisher inertia discrepancy;
`source_metadata.yml` records this restriction and does not enforce it at solve time.
The staging-schema checks reported above apply to separate source research,
not validation or enforcement of this authored pointer restriction.
The discrepancy values and publisher comparator remain in the private evidence;
no numeric source data is copied into this document. The finding is recorded in private
[evidence PR 44](https://api.github.com/repositories/1370823847/pulls/44),
commit `d3cdde0ed247a4d112b5139f9e66d3ab15e92bd2`, owner-relative
`docs/reviews/ship-plate-study/local-loss-diagnostic/source-database-verification.json`.
This source-verification finding does not qualify other sections or alter the
original synthetic cases or their acceptance status.

The separate diagnostic manifest records UTC with +00:00. The preserved original
manifest's executed_utc string has offset -05:00; it denotes 2026-10-06T01:19:43Z,
and is not a naive UTC timestamp. No original run record was rewritten.

Continuation readback also exercised the existing DataCatalog.load_catalog/load
methods by loading their existing module file directly. Both local research and
the unchanged AISC YAML datasets loaded successfully. This avoids the legacy
package initializer, not the existing data pipeline; no replacement loader or
mocked dependency was written. Optional pyarrow ABI warnings persist. This verifies
the YAML catalog route only, not package initialization, Parquet or database readiness.

Independent Codex and Claude artifact reviews passed: both reran nine tests;
Claude independently reproduced all 54 diagnostic points from k and JO equations.
Gemini remains unavailable; no authentication or trust configuration changed.
Browser checks verified saved-patch, full-size-patch and UNCOMPUTED retrieval.
The previous public CI client scan rejected a physical hostname in this document;
it is replaced with a generic workstation label while exact private provenance
is retained. No deny pattern, exclusion, baseline or security configuration changed.

Diagnostic length sensitivity is specifically limited: k=4 whenever patch length
is at least its breadth. Only the 300x600 mm patch in this grid uses the shorter-field
branch, k=6.25. These artificial-support effects are not measured corrosion-length
benefits. Patch position is absent from the wrapper.

The private data repository retains the diagnostic at commit
4754b1cea1590f06c00e8e6f7956a3fd0eb2646a, path
docs/reviews/ship-plate-study/local-loss-diagnostic/manifest.json, run
ship-local-diagnostic-a30c6daa794e7cf8. Result SHA256
a30c6daa794e7cf8be81ae775be67034779d474632cfa86818360e52f3745036;
published code 10bbc73af131f6cb85ff477ec7dca350d0882dae. Original 40-case owner
and result hashes remain unchanged. Merged private PR 44 carries both runs.

Latest source continuation: Ovako's official flat-bar dimension sheet was inspected
as a rendered graphical production envelope. It supplies no discrete stock table,
grade, length or section properties; graph boundaries are not digitized and no
rectangle properties or marine grade are inferred. The filename year 2025 is not
an established printed edition. Internal staging now contains six sources, three
products and four sections, with this gap explicitly recorded. Temporary public
PDF/PNG inspection files are removed after review; source originals are not
retained in either repository. This source does not qualify the authored 200x10 fixture.
