# Catenary route qualification and installation analysis

Status: **DRAFT**, pending maintainer review. Static screening only.

## Summary

The modern simple solver and both legacy vertex calculators agree on their
overlapping inextensible, uniform-weight, horizontal-tangent boundary condition.
The installation utility integrates signed constant-weight sections and retains
infeasible candidates. It does not clear the quarantined lazy-wave analyzer or
qualify native exports, elasticity, bending, fatigue, current or dynamics.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| DRAFT 1 | 2026-10-22 | Establish route contracts, input checks, screening and evidence gaps for independent review. |
| DRAFT 2 | 2026-10-25 | Bind qualification observations to direct behavioral assertions and retain broader route gaps. |
| DRAFT 3 | 2026-11-05 | Separate unqualified native conventions from analytical metadata and test the legacy simple-plot datum. |
| DRAFT 4 | 2026-11-06 | Align the simple-plot axis label with its sea-level datum, state its angle-route input requirement and limit coverage claims to the tested inputs. |
| DRAFT 5 | 2026-12-24 | Correct the legacy force dispatch without weight and record the completing sweep regression (#2756). |
| DRAFT 6 | 2026-12-26 | State that the legacy wrapper also refuses a bad supplied value the selected route does not use (#2756). |

## Sources and applicability

The public [Catenary Curve (2019), equations (1), (3), (4), (9), (10), (14), (34)](https://www.mygeodesy.id.au/documents/Catenary%20Curve.pdf)
was opened for this analysis. Its force balance and geometry establish the
identities below. Its ordinate is measured above the mathematical directrix;
subtract `a` to put the vertex at zero. The signed-section extension below is an
explicit integration of the same equilibrium, not a published lazy-wave example.

[NIST SP 811 (2008), Appendix B.8, length conversion table](https://nvlpubs.nist.gov/nistpubs/Legacy/SP/nistspecialpublication811e2008.pdf)
gives the exact international inch as `0.0254 m`. The legacy area boundary
therefore multiplies square inches by `0.0254²`; modern configurations use SI.
Display conversions use the SI prefix kilo, as described in the same publication.

NREL/TP-500-41958 (2007), section 2.5, could not be opened because the supplied
document hosts did not resolve. *Sea Loads on Ships and Offshore Structures*
(1990), chapter 8, was not available for inspection. Neither is treated as checked
evidence. No licensed standard values have been extracted. DNV-OS-F201 and
API RP 1111 applicability and editions remain **NOT_EVALUATED** for these
installation screens. The historical fatigue criterion remains separately cited
in [engineering-basis.md](engineering-basis.md), E5.

Synthetic hand inputs and supplied limits are examples, not prescribed engineering
values. The existing acceleration default is retained for compatibility and is
assumed, based on previous experience; a calculation must supply its applicable
gravity. Material/fluid presets remain unqualified metadata. No preset strength
or density is an acceptance limit in the new utility.

## Coordinate and units convention inventory

`qualification.route_conventions()` exposes this inventory as package output.
Analytical geometry and force routes use metres, newtons, newtons per metre and
degrees. The legacy simple plot returns metre coordinates only.
Static calculations have no phase variable. Tensions are positive magnitudes;
the vertical resultant is positive upward along the line from touchdown to top,
and positive effective weight acts downward.

| Route | Axes and origin | Angle | Package-output evidence / disposition |
| --- | --- | --- | --- |
| `simple_H` | Vertex `(0,0)`; x toward top, z upward | Top from vertical; touchdown and distribution from horizontal | `test_route_qualification::test_modern_vertex_and_distributions` |
| `simple_top_tension` | Same vertex; force governs span | Same | Same parameterised test |
| `simple_span` | Same vertex; offset is suspended span, excluding any grounded tail | Same | Same parameterised test; `test_audit_regressions::test_geometry_inverse_and_exhaustion` |
| `legacy_force` | Implied vertex; `d` is positive height; `F` is total top tension and `w` already N/m | No calculated angle; any supplied `q` is retained input when `F`, `w` and `d` are supplied | `test_route_qualification::test_legacy_vertex_overlap`, both legacy callers; retention and non-use of `q` checked by `test_legacy_force_metadata_does_not_promise_an_angle` |
| `legacy_angle` | Implied vertex; `BendRadius=a`; `b=1/a` only on the force route | `q` from vertical; a supplied `F` without `w` is retained input | Same test, both legacy callers; `test_legacy_force_without_weight_uses_the_angle_route` |
| `lazy_wave_analyzer` | No coordinates returned | No angle returned | QUARANTINED; `test_lazy_wave_quarantine` |
| `legacy_exports` | Export-specific origin/axes; no common global transformation qualified | NOT_EVALUATED | NOT_EVALUATED for units, force signs and phase as well; missing type data and native evidence |
| `legacy_simple_plot` | X=0 at hang-off, positive toward touchdown; Y=0 at mean sea level, positive upward | No angle output; requires `legacy_angle` result with `BendRadius`; unmodified `legacy_force` output raises `KeyError` | `test_route_qualification::test_legacy_simple_plot_matches_modern_vertex_frame`; coordinate output and requested axis label; `test_generic_plot_uses_requested_datum_and_preserves_default` checks the plotting helper's axis label; `test_simple_plot_refuses_force_output_before_plotting` checks the input boundary |
| `installation_sections` | Vertex `(0,0)`; x toward top, z upward; `touchdown_point=(-span,-depth)` is displacement **from hang-off** | Top from vertical | `test_installation_planning::test_piecewise_hand_case` |

The general elastic boundary-value catenary solver, legacy plotting coordinates
and the separate five-segment lazy-wave construction are distinct models. Matching
one vertex case does not make those routes interchangeable. No canonical route is
selected for arbitrary end elevations, prescribed seabed friction, lift-off angles,
point loads, current or finite stiffness. Use a separately qualified model for such
conditions. The modern simple solver rejects ambiguous force inputs, floating
uniform lines and infeasible geometry; force solutions that exceed available
length retain `converged=False`. A supplied force may change the requested span,
which remains an explicit warning. The CLI refuses unconverged output:
`workflow.analyze_simple` raises `ValueError` before the `simple` command writes
a file. That service adds no solver or route; it constructs the configuration,
calls the simple analyzer once and keeps the CLI JSON presentation.

## Bounded convention reconciliation

For the simple horizontal-tangent catenary, let the modern suspended span be
`span`, the rise from touchdown to hang-off be `d`, and the supplied hang-off
depth below mean sea level be `h`. The legacy `simple_catenary_plot` frame is
related to the modern vertex frame by:

```text
X_plot = span - x_vertex
Y_plot = z_vertex - d - h
```

The inverse has `x_vertex = span - X_plot` and
`z_vertex = Y_plot + d + h`. Modern coordinates advance from touchdown toward
hang-off; plot points advance from hang-off toward touchdown. At hang-off the
plot coordinate is `(0, -h)`; at touchdown it is `(span, -d-h)`. These are
geometric translations and a horizontal reflection, without a force or phase
transformation. The top angle remains measured from vertical; the returned
angle distribution remains measured from horizontal.

The package-output regression uses horizontal-force, top-force and span controls
in the modern analyzer to supply the angle to the legacy angle route. That
route supplies the plot input, including `BendRadius`; unmodified legacy
force-route output lacks that field and raises `KeyError` before plotting.
The plot receives two distinct inputs, one per hang-off depth; the modern
control variants do not establish three plot input routes.
Three independent hand points for `a=3 m` and
`d=2 m` establish the reflection, ordinate offset and metre scale, including
an interior ordinate derived from `cosh(ln(3)/2)=2/sqrt(3)`. The plotting callback
is replaced in the coordinate test to inspect the returned arrays and the
requested mean-sea-level elevation label. A separate test reads the real
plotting helper's axis label and checks its unchanged seabed default for the
lazy-wave callers. No saved image or native model is produced.

`route_conventions()` records static phase as `NOT_APPLICABLE`. Native exports
receive explicit `NOT_EVALUATED` fields for units, axes, origin, angles, force
signs and phase; they inherit no analytical defaults. This records missing
evidence rather than choosing a native convention. The legacy force route
returns `S`, `X`, `THorizontal` and `b`; it does not calculate `q`. A `q` already
present in its input dictionary remains input metadata when `F`, `w` and `d`
are supplied; a missing weight does not establish a valid force-route input.

### Readiness and discovery boundaries

The [historical test report](../../../../../docs/domains/catenary/catenary_test_results.md)
refers to the separate general catenary solver and earlier repository paths.
Its readiness statement and pass counts do not qualify this simple analyzer or
its exports. The current package tests establish the bounded contracts listed
above. The [module registry](../../../../../docs/registry/module-routing.yaml)
routes discovery to the knowledge pack; domain maturity does not supply
numerical evidence. The [workflow registry](../../../../../docs/registry/workflows.yaml)
describes an angle-based geometry route, not a native statics result.
Knowledge-pack sections 6 and 10 retain historical observations and discoveries;
only a direct behavioral assertion can qualify a discovered function. This
reconciliation does not clear the remaining inventory.

### Standards and review record

The following records reconcile existing repository labels, without selecting
a governing design code or claiming inspection of licensed clause text.

| Reference | Edition and clause record | Applicability / disposition |
| --- | --- | --- |
| DNV-OS-F201, Dynamic Risers | Report sample names 2010; a governing edition and clause are not established | NOT_EVALUATED for the simple solver and native exports |
| API RP 1111, Design, Construction, Operation, and Maintenance of Offshore Hydrocarbon Pipelines | README names the reference without edition or clause | NOT_EVALUATED; no riser applicability inferred from the label |
| API 5L | Material presets do not identify an edition or table | NOT_EVALUATED; presets do not establish design acceptance |
| DNVGL-RP-C203 | April 2016, section 2.2, equation (2.2.1), as recorded in [engineering-basis.md](engineering-basis.md), E5 | Historical fatigue-report criterion only; no static catenary or native qualification inferred |

Table 1. Existing standard labels and the limits of their recorded evidence.

Review responsibility is assigned to the documentation and engineering
maintainers, with riser and mooring engineering review required for clearance.
The record remains **DRAFT** until a maintainer records the applicable edition,
clause citation, evidence and disposition for every open item below. Role
assignment is not evidence that a reviewer has accepted or completed the work.

| Open item | Responsible maintainer | Evidence needed for clearance | Status |
| --- | --- | --- | --- |
| Governing standards | Engineering maintainer | Applicable editions and clause citations checked against accessible authoritative text | OPEN |
| Native export coordinates and units | Riser and mooring engineering maintainer | Qualified type data, connection-frame transformation and target-version load/statics comparison | OPEN |
| RAO phase and motion conventions | Riser and mooring engineering maintainer | Dataset provenance, axes/origins, phase signs and target-version comparison | OPEN |
| Historical readiness and section-10 discoveries | Documentation maintainer | Claim-to-function-to-assertion review of the remaining inventory | OPEN |
| Legacy force dispatch without weight and dependent sweep | Engineering maintainer | Resolved for #2756: `catenaryEquation` selects its force branch only when `F` and `w` are both supplied, as the adapter does. `F` with `q` and `d` but no `w` uses the angle route and keeps `F` as input; `F` with neither `w` nor `q` raises `ValueError`. `CatenaryCalculator` checks `F`, `w`, `d` and `q` with `digitalmodel.common.validate`, which refuses booleans, NaN, masked, complex, date and text values. `catenaryEquation` also applies these checks to a supplied value that the selected route does not use. Evidence: `test_legacy_force_without_weight_uses_the_angle_route`, `test_legacy_force_without_weight_or_angle_fails_loudly`, `test_legacy_sweep_completes_with_an_axial_line_force`, the two refusal sweeps and `test_legacy_equation_refuses_every_bad_supplied_input` in `test_route_qualification`. | CLOSED, pending maintainer review |
| Final clearance | Documentation and engineering maintainers | Recorded independent review and disposition of the open evidence | DRAFT |

Table 2. Remaining review record for #2755; no approval is recorded.

Lesson: an unevaluated route requires explicit unknown conventions; inheriting
analytical defaults overstates its evidence.

## Governing method

For uniform weight `w>0`, horizontal tension `H>0`, `a=H/w`, depth `d>0`:

```text
z = a(cosh(x/a)-1)             [source equations (4), (9)]
s² = d²+2ad                   [source equations (10), (34)]
V = ws; T² = H²+V²; T = H+wd   [source equations (1), (3), (14)]
theta_vertical = atan2(H,V)    [source equation (1)]
curvature(vertex) = 1/a        [differentiate equation (9)]
```

The implementation evaluates the equivalent span identity
`x=2a asinh(sqrt(d/(2a)))`, avoiding cancellation in `acosh(1+d/a)` for a
nearly horizontal line. The synthetic limit regression uses `a=1e16 m` and
`d=2 m`; the series limit independently gives `x=sqrt(2ad)=2e8 m` to
floating precision. These magnitudes test conditioning, not installation scope.

For a constant signed weight section, advancing arc distance from bottom to top:

```text
V1 = V0+wL; T0=hypot(H,V0); T1=hypot(H,V1)
dx = (H/w)[asinh(V1/H)-asinh(V0/H)]
dz = (T1-T0)/w = L(V1+V0)/(T1+T0)
k = |d atan(V/H)/ds| = |w|H/(H²+V²)
```

These integrals follow from `dx/ds=H/T`, `dz/ds=V/T`, `dV/ds=w`. Horizontal
tension and tangent direction remain continuous at section interfaces; curvature
can jump as weight changes. Maximum curvature is evaluated at the smallest
absolute V within each section, including an internal zero crossing.

The lazy-wave screen has a lower bare section, a uniformly buoyant section and an
upper bare section. `buoyancy_start` and `buoyancy_length` are arc distances from
touchdown. `net_buoyancy` is positive upward N/m **after including bare weight**,
not an additional module force to subtract twice. The start, buoyant length and
total suspended length determine the upper length. The integrated vertical load
determines H from either hang-off angle or top tension. Cases without both hog
and sag reversals, with sag on/below seabed, or with hog at/above hang-off are
rejected. Module discontinuities are idealised as distributed weight changes.

## Sweep and constrained selection

`planning.sweep_simple` accepts one fixed water depth and lists of alternative
hang-off angles, top tensions and suspended lengths. Each entry independently
determines the other quantities; they are not three independent boundary inputs.

`planning.sweep_lazy_wave` crosses suspended lengths with alternative angle and
tension controls. Water depth is calculated, so specify the permitted depth
interval in `PlanningLimits`. This is a free-span screen, not a fixed-endpoint
solver. It reports touchdown displacement, bottom tension, maximum curvature,
top force, length and the internal extrema.

`select_optimal(sweep, objective=..., limits=...)` returns the least finite
objective among feasible **supplied candidates**. All eight limit fields are
required. No capacity, safety factor or acceptance default is inferred. An empty
feasible set gives `best=None`, `feasible=False` and every rejection reason.
Ties retain the first candidate. This is a grid selection utility; no continuous
global optimum or installation operability is asserted.

## Synthetic 1000 m worked comparison

Run `PYTHONPATH=src python examples/subsea/catenary_installation_screen.py`.
Inputs are depth `1000 m`, bare weight `100 N/m` and net buoyant-section uplift
`100 N/m`. Let `lambda=1000/(12-2sqrt(13))`. The lazy-wave section lengths are
`4lambda`, `6lambda`, `6lambda` and H is `300lambda N`.
The simple catenary uses the same H, depth and bare weight. These are synthetic
values, not installation limits or a like-for-like optimisation.

The unscaled hand construction has H=3, lower V=4, post-buoyancy V=-2 and top V=4.
The tension magnitudes are 5 at the lower interface/top and `sqrt(13)` at the
upper interface. Adding the three exact section rises gives `12-2sqrt(13)`;
adding spans gives `9ln(3)+6asinh(2/3)`. Scaling to depth gives:

| Route | Depth m | Span m | Suspended length m | Top kN | Bottom kN | Top angle deg | Maximum curvature 1/km |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Simple vertex | 1000.0 | 1007.3 | 1501.0 | 162.6 | 62.6 | 22.7 | 1.6 |
| Piecewise lazy wave | 1000.0 | 2847.9 | 3341.1 | 104.4 | 62.6 | 36.9 | 1.6 |

The longer buoyed shape reduces top load in this equal-H comparison and consumes
more span and length. It does not establish a preferred installation. Supply
length, depth, curvature, tension and span limits, select the objective, and review
the resulting feasible candidates. Independent scaled hand checks and numerical
quadrature are in `test_installation_example.py` and `test_installation_planning.py`.

## Report evidence and remaining qualification

Both HTML builders and the fallback receive the same evidence sections. Renderer
selection and fallback reason appear in an HTML comment. Standard edition,
calculation identity (`run_id`) and an explicit UTC calculation timestamp are
required evidence fields. Render time cannot fill a missing calculation time.
Missing strength, fatigue, code-check or revision groups flag partial evidence;
known failures remain FAIL and a passing subset cannot roll up to PASS. Supplied
metadata is not authenticated. Neither complete rendering nor custom mode
certifies a design. Revision history follows the executive summary.

Every historical section-6 row has a disposition in `qualification.json`, checked
against the pack. TESTED records name package regressions; NOT_EVALUATED records
carry a reason. Historical line numbers identify the original observation, while
function names and updated links locate current code. The old inventory is retained
so omissions are visible. Native exports, RAO conventions, material presets and
fatigue-spectrum applicability require separate evidence. Annular buoyancy sizing
and numeric fatigue-bin conditioning have the bounded offline contracts in
[input-conditioning.html](input-conditioning.html). The legacy lazy-wave
hang-off vertical force now equals the submerged weight of the hang-off segment
(#4288); see `test_static_reconciliation`.

### Qualification evidence audit

All 36 previously TESTED observations are checked against their named assertions.
That audit recorded 35 TESTED and 51 NOT_EVALUATED observations. After the
input/default qualification and the #4288 legacy vertical-force fix, the record
holds 54 TESTED and 32 NOT_EVALUATED observations
out of 86 historical observations, including 33 explicit
[input contracts](input-conditioning.html). The broader-route observation remains NOT_EVALUATED:
a vertex overlap case cannot qualify arbitrary endpoints, elastic routes or
native coordinate transformations. These counts describe evidence dispositions,
not engineering acceptance or branch coverage.

Direct `get_fluid` calls assert that water resolves to the seawater object and
empty resolves to the air object, including case normalization. This establishes
alias compatibility without qualifying preset densities. The coated-module hand
case uses riser, foam and outer-coated diameters of 2.2, 3.0 and 3.2 m. Annular
areas of 1.04pi, 0.31pi and 1.35pi with synthetic densities of 1, 3 and 2 kg/m³
give module force `-0.73pi*g N/m`. The direct method, calculator and weight profile
are checked at accelerations of 2 and 4 m/s²; the calculator override is checked
independently of configuration gravity. Absent and zero-density coatings retain
separate assertions, including displaced volume for a zero-density shell.

The remaining mappings are checked in the following groups:

| Observation group | Direct evidence and scope |
| --- | --- |
| Vertex geometry, angles and legacy force route | Hand triangle, inverse/exhaustion and infeasible-force assertions in `test_route_qualification` and `test_audit_regressions`. |
| Riser displaced area and module callers | Annular hand balance and both weight callers in `test_audit_regressions`; configured and override gravity cases in `test_input_conditioning`. |
| CLI exception paths and lazy-wave quarantine | Invalid geometry refuses output; the lazy-wave command exposes quarantine; analyzer calls raise rather than return geometry. |
| Riser gravity, coatings and module keys | Component hand weights, paired-input refusal, absent-coating assertions, duplicate/reserved names and overlap checks in `test_input_conditioning`. |
| Legacy units and inactive branches | Hand inch-area conversion, explicit no-branch errors and inactive-export refusal in `test_input_conditioning`. Missing-resource export tests exercise Python builders only. |
| Report defaults and dictionary coercion | Empty provenance stays missing; empty roll-ups return None and N/A; omitted result groups become empty lists. |
| Report status and renderer paths | Invalid values, marginal display convention, missing evidence, unavailable/incompatible builders and unknown status styling have explicit assertions. Rendering does not authenticate supplied evidence. |
| README example | The example states quarantine and makes no analyzer `analyze` call; the independent analyzer refusal test remains linked. |

Table 2. Audited mappings retain only the scope exercised by their assertions.

The AST inventory test establishes that cited nodes exist. It does not establish
behavioral coverage. Binding regressions protect the corrected mappings, while
the named tests establish their behavior; future TESTED additions require the
same claim-to-assertion audit.
