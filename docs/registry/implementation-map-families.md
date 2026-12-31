# Supplemental engineering families

The [implementation map](implementation-map.yaml) includes existing drift,
extreme-statistics, design-wave, sloshing, geotechnics, scour, pipelay and riser
database members for
review and module knowledge packs. These are bounded inventories of source
definitions, with calculations, data models and delegates identified separately.
Membership establishes neither numerical correctness nor design suitability.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-10-23 | Six source inventories and lookup examples were added so reviews can cite existing methods and their limits. |
| 2 | 2026-12-02 | The HEC-18 calculation was added to the scour lookup, and its source evidence and unresolved candidates were refreshed. |
| 3 | 2026-12-19 | Source lines and digests for the drift, extreme-statistics and geotechnics families were refreshed at revision `bb41176db`, and all 30 other matching names were classified from their source. No member was added or removed. |
| 4 | 2026-12-21 | Added pipelay screening at `1a114c47b` and traced the calls from both analytical branches of the router. |
| 5 | 2026-12-22 | Added `post_scour_vertical_stress_kpa` to the scour lookup and refreshed the scour file digest (#5832). Existing member lines and bodies are unchanged. |
| 6 | 2026-12-23 | `gumbel_quantile` now refuses a `p` outside (0, 1) (#6211), so its body digest and the `drilling_riser/postprocess/extremes.py` file digest were refreshed and `gumbel_fit` moved from line 117 to 122. No member was added or removed. |
| 7 | 2026-12-23 | `assess_liquefaction` now refuses a non-finite `N1_60cs` (#6299), so its body digest and the `geotechnical/liquefaction.py` file digest were refreshed. Member lines are unchanged and no member was added or removed. |
| 8 | 2026-12-24 | Added the riser database family at `8a8a29a81` (#6725), covering its four method families, and rejected `get_buoyancy_tension_factor` as an on-bottom stability candidate. |
| 9 | 2026-12-24 | `run_reel_lay` now adds the reeling-cycle ECA inputs on request (#5870), so its body digest, the `pipelay/workflow.py` file digest and five member lines were refreshed. No member was added or removed. |
| 10 | 2026-12-26 | `api650_convective_period` now refuses NaN, infinity, bool and an underflowed H/D ratio (#6297), so its body digest, the `hydrodynamics/sloshing.py` file digest and five member lines were refreshed. No member was added or removed. |
| 11 | 2026-12-26 | The regeneration at `fdeec718a` (#8397) added `gumbel_mpm` as an extreme-statistics name awaiting review; the text now states it apart from the 30 names that were read (#8510). No member was added or removed. |
| 12 | 2026-12-26 | `LayerFriction` in `geotechnical/pile_capacity.py` (#8553) was read and rejected as a result record, so 31 other matching names were read, not 30 (#8584). No member was added or removed. |
| 13 | 2026-12-26 | Refresh sloshing digests and definition lines after rejecting temporal dimensions (#8140). Membership is unchanged. |

## Scope and method

The earlier repository-wide snapshot retains its revision, searches, groups and
classifications. Each new family's `inventory_scope` records the revision and
exact `source_paths` inspected for this supplement. Source inspection follows
the issue's domain terms; the listed files define the coverage boundary.
The scour scope records the base revision and identifies working-tree amendments
explicitly in `basis`; its per-entry digests identify the inspected source bytes.

For each member, the map records its repository-relative path, exact qualified
symbol, definition line, file digest and normalized AST-body digest. These are
derived from source text without importing a solver. `independent` means a
calculation body, `delegate` means an adapter or composition of existing methods,
and `data_model` means stored data or access to it. These roles do not rank
engineering quality. In particular, a stored theory choice does not implement
the corresponding solver theory.

Algorithm, vocabulary and key searches run independently over each family's
listed source files. `search_audit` counts files per signal, not implementations.
Other matching definition names are kept in `rejected_candidates`, each with the
reason it is not a member; a name found later starts as
`disposition: needs_review`. These rows are excluded from member counts. All eight
families remain `partial`, including when every matching name is accounted for.
Dynamic dispatch and semantic completeness are not established by name searches.

The generator preserves these search boundaries on regeneration and refreshes
their revisions along with source coordinates. The initial supplemental entries
are not added retroactively to the earlier snapshot's identical-body groups.
A full regeneration can rebuild groups across all families.

## Families and limits

| Family id | Members | Coverage and unresolved engineering questions |
| --- | ---: | --- |
| `second-order-slow-drift-response` | 5 | Mean-force integration, Newman and full difference-frequency force methods, plus QTF diagonal accessors. Coupled response and finite-duration extremes are NOT_EVALUATED. |
| `extreme-statistics` | 14 | Gumbel, Weibull and Rayleigh fits or quantiles across response, current and postprocessing modules. Distribution selection and statistical qualification are NOT_EVALUATED. |
| `design-waves` | 5 | Prescribed regular-wave data, input builders, a surface-elevation evaluator and linear dispersion. Conditioned design waves, crest selection and breaking limits are NOT_EVALUATED. |
| `sloshing` | 8 | Analytical modal periods, equivalent geometry and resonance screening. Empirical constants, tolerances, nonlinear impact and CFD qualification are NOT_EVALUATED. |
| `geotechnics` | 22 | Piles, anchors, mudmat bearing, liquefaction and configuration routes; a slope-analysis delegate is identified. Soil parameters, empirical factors and compliance are NOT_EVALUATED. |
| `scour` | 7 | Sediment-motion threshold conversion, pipeline and monopile screens, the HEC-18 circular-pier screen, armour thickness, post-scour vertical stress and a configuration delegate. Marine HEC-18 use is limited to steady-current screening. Legacy curve attribution and design suitability are NOT_EVALUATED. |
| `pipelay-screening` | 9 | Five delegates connect the router to four calculations for sagbend, residual curvature, lay rate and stinger radius. Numerical and native solver qualification are not established. |
| `riser-database-tables-and-lookups` | 12 | Bounded table loading and its manifest delegate, two unit-converting catalogue extractors in the table generator, seven cited factor lookups and one wiki-side criteria lookup. Factor values and clause text are not checked against the licensed standards. |

The inventory holds 82 members. The 31 other matching names in the same source
files were read and are not members: they are result records, classes that hold a
mapped method, configuration adapters, input checks and simple accessors. One
more name, `gumbel_mpm` in `drilling_riser/postprocess/extremes.py`, was found by
the regeneration at `fdeec718a` (#8397) and awaits review
(`disposition: needs_review`), so it is not among the 31 or the members. These
counts cover the listed files only.

## Pipelay screening routes

For [issue 2766](https://github.com/vamseeachanta/digitalmodel/issues/2766),
the [router](../../src/digitalmodel/pipelay/workflow.py) calls `run_jlay` or
`run_reel_lay`. The first uses `JLayConfig.calculate_sagbend` for tension and
strain. The second calls `_reel_result` for straightening and residual curvature.
Both can call `_operability`, which requests a table from
`LayOperability.generate_operability_table`. Each row calls
`LayOperability.lay_rate_at_hs`. Only the J-lay route requires welding.
The router calls [calculate_stinger_radius](../../src/digitalmodel/orcaflex/pipelay_analysis.py)
for both routes. The S-lay branch is outside this inventory.

## Worked example: scour lookup

**Input:** family `scour`; retain callable calculation and delegate rows. No soil,
wave or calibration values are supplied because this example locates methods.

**Method:** read `families`, select the exact `id`, then separate rows by
`relation`. The independent hand count comes from the six public calculation
definitions in [scour.py](../../src/digitalmodel/geotechnical/scour.py) and the
single `ScourWorkflow.router` definition in
[cfg_workflows.py](../../src/digitalmodel/geotechnical/cfg_workflows.py).

```python
from pathlib import Path
import yaml

document = yaml.safe_load(
    Path("docs/registry/implementation-map.yaml").read_text()
)
family = next(f for f in document["families"] if f["id"] == "scour")
calculations = sorted(e["symbol"] for e in family["implementations"]
                      if e["relation"] == "independent")
delegates = sorted(e["symbol"] for e in family["implementations"]
                  if e["relation"] == "delegate")
print(calculations)
print(delegates)
```

**Answer:** `critical_sediment_motion`, `monopile_scour_depth`,
`monopile_scour_depth_hec18`, `pipeline_scour_depth`, `post_scour_vertical_stress_kpa`,
`rock_armour_thickness`;
delegate `ScourWorkflow.router`.
Six calculations plus one delegate gives seven callable members. The threshold
converter does not predict scour depth; the delegate does not add an independent
calculation. Result records do not increase that count.

The regression `test_scour_lookup_worked_example` checks these exact sets against
the source-based hand count. No numerical scour result or design acceptance is
implied by the lookup.

## Sources and related defects

The source bodies named by the YAML are the primary evidence for membership,
roles and method descriptions. Existing citations within those bodies are
recorded source claims; their empirical values and standard attributions have
not been independently qualified by this inventory change. No numerical
coefficient, acceptance limit or new calculation is introduced.

For interpreting the statistical distinctions, the public NIST/SEMATECH
e-Handbook [Weibull section 1.3.6.6.8](https://www.itl.nist.gov/div898/handbook/eda/section3/eda3668.htm)
and [Gumbel section 1.3.6.6.16](https://www.itl.nist.gov/div898/handbook/eda/section3/eda366g.htm)
were opened on 2026-10-23. These describe distribution forms and parameters;
they do not qualify a particular fitting routine or its sampling assumptions.
The e-Handbook is an online reference without an edition year on these pages.
In particular, the zero-location river-current probability plot differs from
the location-estimating maximum-likelihood routine in the postprocessor.

Related issue 2617 concerns full-QTF variance counting. Current source uses
positive lags and excludes the constant diagonal; acceptance against independent
realizations was not rerun here. Related issue 2618 describes an earlier
fixed-location Weibull fit; current source estimates location. Both remain
`not_checked` in `other_defects` because inspection does not independently
establish issue resolution or numerical acceptance.

## Verification and further coverage

Run the implementation-map, search and family tests in `tests/docs`, and run
Ruff on the generator and changed tests. Tests require each new family, selected
reviewed members, live coordinates and digests, partial-coverage metadata, the
lookup answer and bounded regeneration behavior. They use source-based expected
sets and small hand-written search fixtures, without invoking numerical solvers.

Broader inventory reconciliation, conditioned design-wave construction,
finite-duration slow-drift extremes and independent qualification of legacy
empirical methods require further work. No defect is closed by this inventory.
