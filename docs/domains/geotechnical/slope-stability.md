# Slope stability and seepage screening

The slope_stability workflow uses xslope 1.0.3 for two-dimensional plane-strain
Bishop and Spencer circular searches and optional steady finite-element seepage.
Results are screening calculations; no design acceptance threshold is assigned.

## Revision history

| Revision | Date | Change and purpose |
| --- | --- | --- |
| 0 | 2026-10-14 | Add the SI profile interface and public benchmark reproductions for slope screening. |
| 1 | 2026-10-15 | Add the Bishop search benchmark, seepage handoff and example tests, and hosted solver execution; clarify validation limits. |
| 2 | 2026-10-18 | Require an explicit positive-gradient datum; use and report multi-seed grid search. |
| 3 | 2026-10-18 | Isolate seed refinements to prevent cache sharing; preserve thin user-circle mechanisms; disclose group minima, the coarse filter and per-search unsolved counts; require explicit search mode in result records. |
| 4 | 2026-10-18 | Distinguish isolated search metadata; run preflight before the sweep to preserve input diagnostics; clarify thin grid-seeded mechanisms and search cost. |
| 5 | 2026-10-18 | Document the unimplemented datum-below-layer warning and retain its open reference in #2704. |
| 6 | 2026-10-18 | Track the datum-below-layer diagnostic separately in #2785 so the remaining warning has a dedicated acceptance criterion. |
| 7 | 2026-10-19 | Reject positive-gradient datums below the entire layer to diagnose an inactive strength gradient. |
| 8 | 2026-10-22 | Declare optional installation extras and support vertical head boundaries; add an independent confined-flow example. |

## Basis and boundaries

xslope uses soil properties: cohesion, friction angle, unit weight, undrained
strength and permeability. It does not derive properties from CPT, SPT,
laboratory or other test data. Property sourcing remains with the engineer and
<code>data/geotechnical/geotech_database.yaml</code>. Mechanical finite-element runs
would also require stiffness and Poisson ratio; those runs are outside this adapter.
This workflow does not replace mudmat bearing capacity, pile or suction-caisson
capacity, p-y springs or liquefaction calculators.

Potential applications include seabed and shore-approach slopes, pipeline
landfall cuts, trenches and sheetpile seepage, pits, dams, levees and bunds.
Rapid drawdown is an upstream use case; this adapter supports steady seepage
followed by stability only. Transient and staged drawdown, finite-element
strength reduction, reliability studies, test-data interpretation, xslope Studio
and the ai extra are unsupported.

## Dependencies

Imports are lazy. The tested combination is xslope 1.0.3, gmsh 4.15.2 and NumPy
1.26.4. The required range is gmsh>=4.15 and numpy>=1.24.0,<2.0.0.
Install the `slope` extra for limit equilibrium or `slope-seepage` for limit
equilibrium plus seepage meshing. Both pin the benchmarked xslope release;
Gmsh stays outside the stability-only extra, as in the upstream optional FEM
dependency. Neither extra enables Studio or external service integrations.

~~~sh
pip install "digitalmodel[slope]"
pip install "digitalmodel[slope-seepage]"
~~~

`uv.lock` pins xslope 1.0.3 and gmsh, so a locked installation works:
`uv sync --frozen --python 3.12 --extra slope-seepage`. The existing NumPy
constraint remains in force.

Install and import were exercised on Linux x86-64 with Python 3.11 and 3.12.
Stability execution is also exercised on Linux Arm with Python 3.11; Gmsh
installation there is unavailable because no compatible wheel exists.
Windows x64 was exercised from the lock on 18 December 2026 with Python 3.12,
xslope 1.0.3, gmsh 4.15.1 and NumPy 1.26.4: install and import succeed, and the
README Bishop and SEEP-1 reproductions pass. Windows with Python 3.11 is not
tested. Python 3.13 is not established by this work. Linux gmsh
requires the system OpenGL libraries noted in the
[xslope README](https://github.com/njones61/xslope/blob/main/README.md).

## SI profile schema

The [example input](../../../examples/workflows/slope-stability/input.yml)
converts the public README workbook using Pint; it contains no site data.
The adapter accepts SI only and performs no implicit conversion. Positive y is
elevation, not depth. Coordinates are metres, weights kN/m³, strengths kPa,
angles degrees, conductivity m/s and seismic coefficient dimensionless.

| Field | Meaning |
| --- | --- |
| units | Literal SI |
| ground_surface_m | Increasing-x polyline of [x, elevation] |
| bottom_elevation_m | Horizontal model base elevation |
| water_unit_weight_kn_m3 | Explicit positive water unit weight |
| layers | One to fifteen layers, ordered top to bottom |
| unit_weight_kn_m3 | Positive bulk weight; gamma_kn_m3 is an alias |
| saturated_unit_weight_kn_m3 | Optional saturated weight, at least bulk weight |
| c_kpa, phi_deg | Drained effective cohesion and friction angle |
| su_kpa | Alternative undrained strength; existing Su_kpa spelling accepted |
| su_gradient_kpa_per_m | Non-negative strength gradient; default zero |
| reference_elevation_m | Required explicit strength datum when the gradient is positive; immaterial at zero gradient |
| permeability_m_s | Optional positive isotropic conductivity |
| top_boundary_m | Lower layers only: full-width increasing-x polyline |
| water_table_m | Optional full-width piezometric line |
| seismic_coefficient | Non-negative horizontal pseudo-static coefficient; default zero |
| circles | One to ten starting circles with x_m, y_m, positive radius_m |
| seepage.element_size_m | Positive target linear-triangle mesh size |
| seepage.heads_m | Two to five head blocks, each with head_m and boundary_m |

Head boundaries are ordered polylines with finite coordinates and no consecutive
duplicate points. Vertical segments and either traversal direction are supported;
the increasing-x restriction still applies to ground, layer and water-table
surfaces. Two different heads cannot share a boundary segment of positive
length. Reversing a polyline or adding a vertex on a slope leaves this check
unchanged. A shared endpoint or a single crossing is allowed.
Each head is a prescribed **total** head in metres above the model
datum, held along its polyline. This maps to the upstream plain specified-head
condition, rather than a reservoir level or an exit face. Boundary placement on
the intended mesh edges remains the engineer's responsibility. An omitted
seepage block requests stability alone; an explicit null block is rejected.
See the upstream [boundary conditions](https://xslope.org/en/latest/seep/overview/#boundary-conditions).

Undrained strength maps to upstream cp behavior:
Su(y) = su_kpa + su_gradient_kpa_per_m × max(0, reference_elevation_m − y).
This is the governing cp equation in xslope 1.0.3, `xslope/slice.py`
(strength at the slice base). A positive gradient without an explicit
reference_elevation_m is rejected before importing the solver. Constant strength
(gradient zero) may omit the datum because the equation is independent of it.
An explicit datum strictly below the minimum elevation of the layer's lower
boundary is rejected with a ValueError naming the layer index and
reference_elevation_m. Such a datum makes the positive gradient inactive
throughout the layer. The lower boundary is the next layer's top polyline, or
bottom_elevation_m for the lowest layer. Every polyline vertex is considered,
including interior low points. This diagnostic implements the rejection option
in #2785, supplementing the missing-datum check in #2704.

Equality with the minimum lower-boundary elevation remains accepted, as does a
datum that activates the gradient in only part of the layer. These are input
diagnostics rather than an assessment of the intended strength distribution;
check the datum against the full layer geometry. Zero-gradient profiles remain
independent of the datum. Validation precedes optional solver imports and does
not modify the supplied profile. The cp material model is also described in the
upstream [input-template material properties](https://xslope.org/en/latest/usage/input_template/).
For example, su_kpa=5, gradient=1.5 and reference=-100 m give Su=20 kPa at
z=-110 m; the same relative geometry at a +100 m datum gives the same strength.
Undrained layers use total stress; drained layers use the piezometric line when
supplied. Seepage supplies its nodal pore pressures to drained layers on the
same model before stability runs. Every seepage layer requires conductivity.

Overlapping existing fields are accepted only where units and meaning match
(Su_kpa, phi_deg). SPT counts, stress samples and pile geometry are not slope
properties and are rejected. Unknown fields, conflicting aliases, Booleans,
non-finite numbers, negative strengths, crossing boundaries and a units label
other than SI are rejected. Numeric values are not checked for unit plausibility;
the caller shall supply values in the declared units. Layer tops span the same
horizontal extent. Vertical or
overhanging ground, layer and water-table polylines are unsupported. Head
boundary polylines may be vertical and run in either direction; other boundaries
remain no-flow by default. Upstream preflight checks whether specified heads bind
mesh edges.

## Running and reading results

~~~python
from digitalmodel.engine import engine
result = engine("examples/workflows/slope-stability/input.yml")
~~~

Set slope_stability.outputs.directory to the output directory. Temporary workbooks
are populated from the installed upstream template there and removed after
loading; source workbooks are untouched. The JSON summary records xslope_version,
units, requested slices, each method's FS, critical circle, search_mode and search convergence.
Seepage adds discharge per unit out-of-plane width, length/time units,
convergence and relative mass-balance error. No design report is generated.
A failed seepage convergence stops calculation. A non-converged search is
labelled not_converged; a converged search is screening_only. Geometry bounds
and soil properties require engineering review. Each method searches independently.
The adapter records search_mode="grid_seeds_isolated" for its combined search and
"fixed_circle" for a direct evaluation. This distinguishes the adapter from
upstream `circular_search(seed="grid")`, which shares a refinement cache and
applies its thin-surface filter during refinement. Preflight checks the model
and method before the adapter starts its coarse sweep, so missing inputs retain
their diagnostic instead of appearing as an empty search. The search uses xslope 1.0.3
`_grid_seed_circles` to retain coarse tangent families, then calls
`circular_search(seed="circles")` separately for every retained seed and every
user circle. Each refinement has its own cache, including when two seeds share a
centre but have different depths. The lowest solved FS is reported. The upstream
coarse sweep retains at most four families within 25% of its coarse minimum;
it can discard a family whose refined minimum would govern.

The coarse sweep excludes surfaces thinner than 5% of the slope height
(maximum minus minimum ground elevation in `_grid_seed_circles`). Refinement applies no thin-surface filter, preserving thin mechanisms
from user circles. Grid-seed refinements can also converge to a surficial sliver
on a cohesionless face after the coarse seed passes the filter. Such a surface
is retained and can govern, unlike upstream grid mode. Assess whether that
mechanism belongs in the calculation and check sensitivity to the search bounds
and slice count. JSON records `grid_thin_surface_filter="coarse_only_5_percent"`
and `search_factors_of_safety` with separate `grid` and `user_circles` minima;
a null minimum means that group produced no solved surface. Unsolved counts
include the sweep and all refinements, with their individual records retained.
Convergence describes the selected refinement and does not certify a global
minimum. Geometry bounds, coarse family retention and unsolved trials can omit
mechanisms. Screening requires sensitivity checks and engineering review.
The governing upstream implementation is `xslope/search.py` in version 1.0.3;
its seed helper defaults to `keep=4`. Profile construction and searches of
workbook-loaded models reject other xslope versions. Direct workbook
fixed-circle evaluation records the installed version without this guard.
A rejected solver result in a nonempty seed cache stops the method rather than
reporting another seed as if that rejection had not occurred.

## Search cost

A single paired timing of the README workbook's 40-slice Bishop search with one
user circle took 6.3 s for the adapter (three grid seeds plus one user-circle
refinement) and 5.9 s for one upstream `circular_search(seed="grid")` call:
1.1 times the upstream duration (7.6 % longer). Both reached the pinned README
minimum. Timing excludes workbook loading and uses xslope 1.0.3, Python 3.11,
NumPy 1.26.4 and Linux Arm with one process and one numerical thread. This is
one observation, without repeated samples or an uncertainty estimate.

The adapter performs one sweep and up to four grid-seed refinements plus one
refinement per user circle, for each requested method. A ten-circle profile can
therefore launch up to fourteen independent refinements per method. Geometry,
method, trial failures and convergence affect cost; the measured ratio for one
circle does not predict the ten-circle case or Spencer duration.

## Benchmarks and limits

Tests reproduce README Bishop FS = 1.279 at 20 slices and pin the adapter search
re-baseline FS = 1.214733 at 40 slices to 0.01% relative tolerance (still rounding
to the published 1.215). Tests also reproduce
[SEEP-1](https://xslope.org/en/latest/tutorials/seep01_sheetpile/) discharge
40.111 m³/yr per m on a 0.5 m linear-triangle mesh. A 1% relative tolerance
allows mesh/platform variation and printed-value rounding. The equivalent SI
profile and workbook each reproduce the search minimum. The SI single-circle
result is also compared directly with the README workbook at 1e-8 relative
tolerance. Spencer searches are exercised for convergence and serialization;
no published Spencer benchmark is established here. Fixture provenance,
digests and upstream licence notices accompany the workbooks.

The synthetic two-family regression uses a shallow fill above a stiff crust
and a weak undrained foundation. The search is bounded above by a directly
re-evaluated deep circle (FS=0.689, with 1% search tolerance) obtained from an
earlier xslope 1.0.3 grid search. This is a repeatability check, not an
independent minimum: the circle is tangent to the model floor
and exits near the domain edge. Domain expansion remains necessary to assess
boundary sensitivity. These synthetic values are test bounds only.
Stability tests run without Gmsh; only seepage solves skip when it is absent.

The SI profile-driven seepage test checks metre/second units and the drained
material pore-pressure handoff before both stability searches solve. Failed
seepage convergence raises RuntimeError before its outputs are consumed,
including when those outputs contain NaN. The YAML example is compared with
the public workbook conversion and run through the engine with temporary output.

At the previously reviewed revision, hosted tests skipped the solver module
because xslope was absent; solver benchmarks were local only. The specialized
hosted shard now includes an additional geotechnical test step with xslope 1.0.3
and gmsh>=4.15, plus the Gmsh runtime libraries. Hosted success at a new revision
shall be confirmed from that step's result; configuration alone is not evidence
of a completed hosted solve.

The upstream [validation overview](https://xslope.org/en/latest/verification/)
and [groundwater corpus](https://xslope.org/en/latest/verification/rocscience_groundwater/)
are author-reported benchmarks, not independent qualification. The adoption issue
records two mismatches among 21 groundwater problems, a single maintainer and a
1.0 release date of 2026-10-11. The release is new and changes rapidly; the exact
pin and both reproductions need reassessment on every version change. These two
examples do not establish suitability for a particular design or all seepage
boundary conditions. See the upstream
[input template](https://xslope.org/en/latest/usage/input_template/) and
[seepage-to-stability interface](https://xslope.org/en/latest/seep/seep_slope/).

## Confined seepage worked example

The [confined-flow input](../../../examples/workflows/slope-stability/seepage-input.yml)
uses synthetic properties and geometry supplied for this calculation. It is a
saturated rectangle, 20.0 m long and 10.0 m thick, with isotropic conductivity
1.0 × 10⁻⁵ m/s. The vertical left and right sides have prescribed total heads
12.0 m and 10.0 m respectively; the top and bottom are impermeable. These are
illustrative inputs, with no design acceptance limit or inferred soil properties.

The governing equation is ∇·(k∇h) = 0 and Darcy velocity is v = −k∇h
([xslope seepage overview, governing equations](https://xslope.org/en/latest/seep/overview/),
accessed 2026-10-22). With constant conductivity, these boundaries give the exact
linear field h(x) = 12.0 − (2.0/20.0)x. Integrating the horizontal velocity over
the 10.0 m thickness gives the discharge per unit out-of-plane width:

~~~text
q/width = k × thickness × (left_head − right_head) / length
        = (1.0 × 10⁻⁵) × 10.0 × (12.0 − 10.0) / 20.0
        = 1.0 × 10⁻⁵ m²/s
~~~

Run the seepage calculation from the repository root in an environment with
`slope-seepage` installed. Supply an existing scratch directory as the argument;
all temporary inputs are written there.

~~~sh
python - "$SCRATCH_DIRECTORY" <<'PY'
from pathlib import Path
import sys
import yaml
from digitalmodel.geotechnical.slope_stability import build_slope_model, run_seepage

source = Path("examples/workflows/slope-stability/seepage-input.yml")
profile = yaml.safe_load(source.read_text())["profile"]
model = build_slope_model(profile, Path(sys.argv[1]))
result = run_seepage(model, profile["seepage"]["element_size_m"])
print(f"Discharge per width: {result.discharge_per_width:.1e} m²/s")
print(f"Converged: {result.converged}")
PY
~~~

The independent expected answer is `1.0e-05 m²/s`. The regression compares the
finite-element discharge with this answer to 1.0 % relative tolerance, allowing
numerical variation; the linear field is representable by linear triangles.
This example checks steady confined flow only. It does not establish a slope
factor of safety, a free-surface solution or a design disposition. The shared
profile includes unused strength and circle inputs; the example calls only the
seepage adapter. Numerical execution requires Gmsh and remains untested where
that dependency is unavailable.

## Third-party licences

xslope is Apache-2.0; gmsh is GPL and is not vendored. Workbooks retain the
upstream Apache-2.0 licence and notice. See
[third-party notices](THIRD_PARTY_NOTICES.md).

## Continual improvement

Extend the confined-flow benchmark to cover sloping boundaries with a known discharge.
