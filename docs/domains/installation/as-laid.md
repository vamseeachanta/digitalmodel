# S-lay touchdown to global buckling and free-span fatigue

In this synthetic example, carrying 200 kN tension and 0.0005 m⁻¹ curvature
into service reduces the compressive force from 314.411 to 114.411 kN.
The installation model predicts the **loaded** touchdown state. How much
survives unloading is **not established**. Both retention fractions are required
scenario inputs.

From the repository root with the existing Python 3.12 environment, run

```sh
PYTHONPATH=src python3.12 scripts/pipelay/as_laid.py
```

The script prints JSON. It needs no OrcaFlex session. The two load cases use
the same pipe and environment. The crest, straight seabed and free span are
alternative locations under the same restrained force.

| Quantity | Relaxed reference | Retained case |
|---|---:|---:|
| Tension fraction | 0 | 0.5 |
| Curvature fraction | 0 | 0.2 |
| Residual tension (kN) | 0 | 200 |
| Residual curvature magnitude (m⁻¹) | 0 | 0.0005 |
| Effective axial force, tension positive (kN) | −314.411 | −114.411 |
| Hobbs mode 3 force ratio | 0.428235 | 0.155830 |
| Adverse crest uplift (N/m) | 0 | 57.205 |
| Download margin (N/m) | not evaluated | 1192.795 |
| Span sag (m) | 0 | 0.036 |
| In-line frequency (Hz) | 0.520962 | 0.789593 |
| Cross-flow frequency (Hz) | 0.520962 | 0.795587 |
| Annual VIV damage | 0.253451 | 0.00152008 |

## What was already available

Paths are relative to `src/digitalmodel/`. The last two groups use the
subdirectories indicated. The existing workflows accept inputs separately.
The new [transfer](../../../src/digitalmodel/installation/pipelay/as_laid.py)
connects `touchdown_state` to `screen_as_laid` without changing those APIs.

| File | Function or method | Scope |
|---|---|---|
| `installation/pipelay/screening.py` | `lay_geometry`, `pressure_screen`, `displacement_controlled_check`, `ar_cable_tension` | S-lay and J-lay catenary, S-lay overbend, pressure, strain interaction and abandonment/recovery |
| `installation/pipelay/integrity.py` | `submerged_weight_per_length`, `horizontal_lay_tension`, `top_lay_tension`, `bending_strain_from_radius`, `minimum_route_radius`, `concrete_crushing_check` | Wet weight, horizontal and departure tensions, route and coating screens |
| `installation/pipelay/stress.py` | `bending_stress_from_radius`, `axial_stress`, `smys_stress_check`, `allowable_bend_radius` | Elastic stress screens |
| `installation/pipelay/lay_report.py`, `installation/pipelay/lay_table.py` | `catenary`, `checks`, `run_case` and `find_limits`, `lay_table` | S-lay positions and load cases. Roller forces and flooded sagbend stress remain unevaluated here |
| `orcaflex/pipelay_analysis.py` | `SLayConfig.calculate_overbend_stress`, `calculate_sagbend_stress`, `calculate_departure_angle_table`, `calculate_stinger_radius`, `JLayConfig.calculate_sagbend` | Analytical installation calculations |
| `pipelay/workflow.py` | `run_jlay`, `run_reel_lay` | J-lay strain and a separate reel-lay curvature estimate |
| `installation/pipelay/ils/closed_form.py`, `installation/pipelay/ils/end_strain.py` | `lay_line`, `sagbend_end_curvature`, `overbend_end_curvature` and `sagbend_end_strain`, `overbend_end_strains` | Smooth stinger and suspended line, rigid in-line structure end effects |
| `installation/pipelay/ils/model.py`, `installation/pipelay/ils/beam.py` | `SlayModel.solve`, `SlayModel.sweep`, `StaticBeam._contacts`, `StaticBeam.solve` | Static beam with continuous or discrete frictionless supports and seabed contact |
| `installation/pipelay/ils/criteria.py` | `overbend_check`, `sagbend_check` | Strain and combined stress criteria |

### OrcaFlex model preparation and readback in `solvers/orcaflex/modular_generator/`

| File | Function or method | Scope |
|---|---|---|
| `schema/equipment.py` | `Stinger._sections_bend_with_the_stinger_radius`, `RollerArrangement.validate_v_angle_for_type` | Arc and roller layout checks |
| `builders/vessel_builder.py`, `builders/roller_builder.py`, `builders/winch_builder.py` | `VesselBuilder._build_support_path`, `RollerBuilder.get_support_geometry`, `WinchBuilder.build` | Stinger supports, roller geometry and winch definition |
| `builders/lines_builder.py` | `LinesBuilder._slay_endpoints`, `jlay_seed`, `_jlay_endpoints` | S-lay and J-lay initial configurations |
| `slay_probe.py` | `screen_case`, `end_a_support_reaction`, `evaluate_static_acceptance` | Weight-only closure, support contact, overbend and grounded tension checks |
| `slay_readback.py` | `support_readback`, `last_contact`, `static_readback` | Extract reactions, lift-off and line results from native statics |

### Pipeline screens in `subsea/pipeline/`

| File | Function or method | Scope |
|---|---|---|
| `api_rp_1111_installation.py` | `slay_bending_check`, `slay_allowable_bending_strain` | API RP 1111 installation bending with pressure when all check inputs are given |
| `pipeline_pressure_dnv.py`, `pipeline_pressure.py` | `dnv_collapse_pressure`, `dnv_propagating_buckle_pressure` and `api_collapse_pressure`, `api_propagating_buckle_pressure` | Local pressure comparisons below |
| `global_buckling/hobbs_lateral.py` | `effective_driving_force`, `lateral_equilibrium`, `critical_state`, `screen_modes` | Restrained compression with residual lay tension, lateral turning points and ratios |
| `global_buckling/axial_profile.py` | `anchor_length`, `is_short_line`, `virtual_anchor_spacing`, `feed_in_per_buckle` | Frictional restraint and feed-in |
| `lateral_buckling.py`, `buckling_common.py` | `LateralBuckling.calculateLateralBuckling`, `CommonBucklingCaculations.get_longitudinal_force_fully_restrained` | Legacy profiles read lay tension. The common force also uses pressure at lay |
| `upheaval_buckling.py` | `UpheavalBuckling.get_upheaval_buckling`, `get_trench_and_rock_burial_model`, `get_required_download`, `get_cover_check` | Burial resistance and comparison with supplied demand. The level 1 eigenvalue solution is incomplete |
| `integrity_workflows.py` | `run_lateral_buckling`, `run_upheaval_buckling`, `run_free_span` | Separate configuration entry points |
| `free_span/__init__.py`, `free_span/models.py` | `FreespanVIVFatigue.assess`, `assess_multi_current`, `PipeSpanInput` | Signed force and sag to VIV and annual fatigue damage |
| `free_span/span_natural_frequency.py`, `free_span/span_onset_screening.py` | `SpanNaturalFrequency.compute`, `SpanOnsetScreening.screening_flags` | Axial stability, modal frequencies and onset |
| `free_span/span_viv_response.py`, `free_span/span_fatigue_damage.py` | `SpanVIVAmplitude.stress_from_amplitude`, `SpanFatigueDamage.damage_per_year` | Cyclic stress ranges and Miner damage |
| `free_span/span_allowable_length.py`, `span_rectification.py` | `SpanAllowableLength.limits`, `design_rectification` | Span limits and intermediate support spacing |
| `free_span/wave_velocity.py`, `free_span/weibull_current.py`, `free_span/jumper_modes.py` | `compute_wave_velocity`, `fit_weibull_current`, `jumper_assessment` | Wave and current inputs, external modes |

## Independent comparator: a beam with bending stiffness

No measured as-laid profile could be used. The publishers of public S-lay
records were not reachable when this check was written, so a measured
comparison is not established. The comparator is an independently solved
profile instead. `installation/pipelay/ils/model.py` `SlayModel` solves the
same lay as a large-rotation beam with EI, continuous stinger contact and an
elastic seabed (10 MN/m²). It is a different estimator from the natural
catenary in `touchdown_state`, not the same formula evaluated twice. The case
is the hand check above, with 540 kN at the firing line
([tests](../../../tests/installation/test_as_laid_comparator.py)).

| Quantity | Natural catenary (`touchdown_state`) | Beam, steel EI 27.347 MN m² | Beam, EI / 100 |
|---|---:|---:|---:|
| Horizontal tension at the seabed (kN) | 400.000 | 400.028 | 402.416 |
| Peak sagbend curvature (m⁻¹) | 0.0025000 | 0.0024663 | 0.0024842 |
| Difference from the catenary | | −1.35 % | −0.63 % |
| Lift-off angle on the stinger (°) | 36.870 | 34.878 | 36.388 |

Table: natural catenary against the beam solution for the hand-check lay.

The beam keeps the horizontal tension to 0.007 %. Bending stiffness spreads
the sagbend over the bending length λ = √(EI/H) = 8.27 m, so the peak
curvature is 1.35 % below 1/a, which is less than λ/a = 2.07 %. The pipe
also leaves the stinger 2.0° earlier. With EI divided by 100 both
differences shrink, so the two solutions share the EI → 0 limit. The
catenary curvature, which the retained-curvature input scales, is therefore
1.35 % above the stiffened value for this pipe. Whether the larger value
governs upheaval is not established, because unloading is not modelled. In the retained case
(fraction 0.2), the beam curvature gives 0.00049326 m⁻¹ in place of
0.0005 m⁻¹. The adverse crest uplift then falls from 57.205 to 56.435 N/m
(114.411 kN × curvature). The force terms do not change.

## Hand checks

All dimensions, loads, material values and retention fractions below define
a synthetic arithmetic exercise. They have no project or measurement basis.
[Tests](../../../tests/installation/test_as_laid.py) use rounded hand values.

### Installation and force

A circular, frictionless stinger starts horizontal at sea level. Its radius
is 200 m and the seabed is 140 m below the surface. The 500 kN lay tension
is at lift-off. Uniform submerged weight is 1 kN/m. With tangent cosine
0.8 the arc drops 200(1 − 0.8) = 40 m. The remaining height is 100 m.
The firing-line tension used by `lay_line` is 540 kN. The horizontal
touchdown tension is 540 − 140 = 400 kN, also 500 × 0.8. The vertical
component is 300 kN, giving 300 m of suspended pipe. The sagbend radius
is 400/1 = 400 m. Its inverse gives 0.0025 m⁻¹. The stinger overbend has
the opposite sense. See the [natural catenary derivation, section 3](https://link.springer.com/article/10.1007/s40868-023-00131-8).

For steel OD 0.300 m, wall 15.000 mm, bore 0.270 m and E = 200 GPa,
annulus area A = 0.013430309 m², bore area Ai = 0.057255526 m² and
EI = 27.347466 MN m². At full restraint, thermal expansion 0.00001/K,
10 K heating, 2 MPa internal pressure rise since laying and Poisson ratio
0.30 give

- Thermal compression EA α ΔT = 268.606 kN.
- Pressure compression Ai Δp (1 − 2ν) = 45.804 kN.
- Using unrounded terms, compression before retention is 314.411 kN.
  With half of 400 kN retained, the signed span force is −114.411 kN.

The helper clips compression at zero. Computing the gross terms first
preserves any excess tension for the span. At full retention the same
case gives +85.589 kN. The lateral and uplift screens then have no compressive load.

### Buckling

For 1,000 N/m operating weight, axial and lateral friction 0.5 and 0.7
give resistances of 500 and 700 N/m. To check the numerical minimum
independently, write each finite [Hobbs](https://doi.org/10.1061/%28ASCE%290733-947X%281984%29110%3A2%28175%29)
mode as P₀ = a/L² + bL(g − 1), g = √(1 + cL⁵). From the mode coefficients
in `global_buckling/models.py`, a = k₁ EI, b = k₃ qA, c = k₂ EA qL²/(qA EI²).
Bracket the zero of −2a/L³ + b(3.5g − 1 − 2.5/g). For the periodic mode
P₀ = a/L² + dL⁶, d = k₂ EA qL²/EI², so L⁸ = a/(3d).
The five minima in mode order are 767.596, 744.915, 734.201, 734.358
and 996.979 kN. Mode 3 at 44.103 m gives 114.411/734.201 ≈ 0.15583.
The straight-line model has no vertical imperfection input.

Take the retained **magnitude** 0.2/400 = 0.0005 m⁻¹ as a separate adverse
crest. A small segment turns through κ ds. Its compressive end forces
supply outward load Pκ = 57.205 N/m at the crest. A sagbend under compression
pushes downward. The reversed sign is a sensitivity assumption. Pipe plus
cover provides 1,000 + 250 = 1,250 N/m, leaving 1,192.795 N/m.
Zero demand leaves the existing cover comparison unevaluated.

### Free-span fatigue

Take the same curvature as midspan sag curvature on a 24 m pinned span.
Twice differentiating y = 4δ x(L − x)/L² gives δ = κL²/8 = 0.036 m.
The assumed seabed gap after sag is 0.5 m. With steel, contents and water
densities 7,850, 1,200 and 1,025 kg/m³ the submerged weight rounds from
997 N/m to 1 kN/m. Added mass coefficient 1 gives effective mass
7,850A + 1,200Ai + 1,025πD²/4 = 246.588 kg/m.

- Euler load π²EI/L² = 468.591 kN. The pinned frequency before sag correction
  is 9.87√[(EI/m)(1 − P/Pcr)]/(2πL²) = 0.789593 Hz with retention.
  The model assumes zero in-line contribution from vertical sag. For
  cross-flow, replace the axial factor inside the radical by 1 − P/Pcr + 0.8(δ/D)² (PET Eq. 4.18), giving 0.795587 Hz.
  At or above Euler compression the span solver raises.
- At 0.30 m/s steady current and no waves, reduced in-line velocities
  are 1.91953 and 1.26648. With total damping 0.015 and stability factor
  1.15 the model gives Ks = 0.438135. In-line onset is
  (0.6 + Ks)/1.1 = 0.943759. Both cross-flow velocities are below 3/1.2 = 2.5.
- On the first in-line response segment, divide excess reduced velocity
  by 10 for amplitude ratios 0.097577 and 0.032272. The cyclic range
  2 × 4.93 × E × D(D − t)/L² = 292.71875 MPa per unit A/D (DNV-RP-F105,
  February 2006, Sec. 6.7 Eq. 6.9 with Table 6-1 pinned-pinned C4 and
  CSF = 0, both assumed pending edition verification) times the unrounded
  ratios gives 28.56255 and 9.44652 MPa. Static curvature enters through
  frequency only. It adds no cyclic range.
- The low-stress branch of class F with cathodic protection in
  `fatigue/c203_sn_tables.py` gives 64.86573 million and 16,392.36 million
  allowable cycles. Multiply frequency by 31,557,600 s/year and divide
  by the corresponding cycle count for the annual damage above.

## Code spread and limits

The two local pressure models share the same geometry, modulus, Poisson
ratio and synthetic SMYS of 400 MPa. These are unfactored
pressures. Neither is a global buckling threshold.

| Local response (MPa) | DNV | API RP 1111 | DNV minus API |
|---|---:|---:|---:|
| Collapse | 33.74494 | 32.33825 | 1.40669 |
| Propagation | 7.51319 | 7.24101 | 0.27218 |

- For the DNV-OS-F101 (2013) collapse model, elastic and plastic pressures
  are 54.94505 and 38.4 MPa; the plastic term uses 0.96 times yield, 384 MPa
  (#5792). Fabrication factor 1, zero temperature de-rating and no elevation
  correction are assumed, and the 2013 clause numbers are assumed pending
  verification; compliance with DNV-ST-F101 (2021) is not established. With ovality 0.005 the cubic
  (p − 54.94505)(p² − 38.4²) − 0.1p × 54.94505 × 38.4 changes sign between
  33.74494 and 33.74495 MPa. API uses SMYS = 400 MPa (plastic 40 MPa) and
  combines the two components by the inverse square root of the sum of
  their inverse squares. The spread includes the different strength bases.
- For propagation, the repository uses DNV-OS-F101 (2013), seamless
  manufacture and 0.96 times yield. The two [propagation relations](https://www.sciencedirect.com/science/article/pii/S0951833912000688)
  give 35 × 384 × 0.05²·⁵ and 24 × 400 × 0.05²·⁴ MPa. This difference
  includes the different strength bases.
- `buckling_common.py` associates the same restrained-force expression with
  DNV-RP-F110 (2007) and API RP 1111 (2009). There is no independent
  second result to rank. [F110](https://www.dnv.com/energy/standards-guidelines/dnv-rp-f110-global-buckling-of-submarine-pipelines/)
  supplies the design context. The Hobbs ratio and crest balance omit
  imperfection initiation, bending resistance at the crest, nonlinear soil
  response and design factors. F110 acceptance is **not established**.
- The [free-span](https://www.dnv.com/services/engineering-analysis-of-free-spanning-pipelines-fatfree-2494/)
  screen uses the repository's DNV-RP-F105 (2006) and C203 (2011) models.
  A second VIV code, long-term exposure, direct wave fatigue, actual span
  profile and field life are **not established**.

No installation benchmark or survey constrains unloading, permanent set,
residual stress, plastic strain, roller loads, vessel motion or hydrodynamic
history here. These quantities and current-edition compliance are **not established**.
After the beam comparison above, `touchdown_state` is listed as a candidate
MCP tool in `tests/contracts/mcp_candidate_functions.yaml`, pinned to this
hand check and stated with these limits. The worked article and a tool for
the full `screen_as_laid` chain are not written yet.
