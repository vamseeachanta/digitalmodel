# Single-tug towing analysis

Use `digitalmodel.marine_operations.towing` to estimate the pull needed to
hold or move a barge, select a towline and symmetric bridle, and examine
whether a following current can close the gap. The calculations use metres,
seconds, kilograms, newtons and degrees. All examples use synthetic inputs.

## Holding a barge against a river current

Take positive x towards the tug. The barge is stationary, with a 60 m²
underwater frontal area and 100 m² exposed to the wind. Each velocity points
**towards** the direction of flow. The inputs below assume negligible waves.

```python
from digitalmodel.marine_operations.towing import (
    Flow, TowEquipment, check_bollard_pull, check_towing_gear,
    drift_force, optimize_tow,
)

loads = drift_force(
    current=Flow((-2, 0), area_m2=60, drag_coefficient=1),
    wind=Flow((-10, 0), area_m2=100, drag_coefficient=1),
    water_density_kg_m3=1000,
)
equipment = TowEquipment(
    continuous_bp_n=200_000, efficiency=0.8,
    towline_mbl_n=650_000, bridle_leg_ulc_n=800_000,
)
pull = check_bollard_pull(
    continuous_bp_n=equipment.continuous_bp_n,
    efficiency=equipment.efficiency, required_pull_n=loads.resultant_n,
)
gear = check_towing_gear(equipment)
assert pull.adequate and gear.towline_ok and gear.bridle_ok

best = optimize_tow(
    equipment=equipment, horizontal_pull_n=loads.resultant_n,
    weight_n_m=200, lengths_m=[100, 150, 200], apex_angles_deg=[45, 50, 60],
    padeye_spacing_m=12, min_span_m=140, max_sag_m=7,
    minimum_safety_factor=3, dynamic_factor=1.3,
)
assert (best.towline.length_m, best.apex_angle_deg) == (150, 60)
```

Current contributes 120 kN and wind 6.1 kN against the tug. The effective
pull is 160 kN, leaving **33.9 kN**. Increasing the current to 2.5 m/s raises
demand to 193.6 kN and the same tug falls short by 33.6 kN.

The 100 m line cannot span 140 m. The 200 m line exceeds the sag limit.
The 150 m line spans 149.65 m and drops 4.45 m below the ends. Each end
supports 15 kN of line weight. Multiplying the end tension by 1.3 gives
165.09 kN, so the line safety factor is 3.94. The 60° bridle needs two
12 m legs carrying 95.31 kN each under the same amplification.

## Model and design checks

- `drift_force` subtracts `tow_velocity_m_s` from each fluid velocity and
  applies `0.5 ρ Cd A |v| v` to that relative vector. Supply projected areas
  and coefficients for the case. Defaults are 1025 kg/m³ for water and
  1.222 kg/m³ for air (DNV-OS-C301, April 2011, Ch. 2 Sec. 1 B101). Add an independent `wave_drift_n` vector when relevant.
  For a depth-varying current, the existing
  [river load model](../../hydrodynamics/river_currents/vessel_forces.py)
  can supply the current force components directly to `DriftForce`.
- The tug must be able to align against the total load. Check its direction
  in `loads.total_n` before using the magnitude. A tug ahead cannot restrain
  a barge overtaking it through a slack line. Yaw and steering authority
  require separate analysis.
- `solve_towline` accepts paid-out length, positive effective weight per metre,
  signed rise from apex to tug and either horizontal pull or span. For pull
  H, weight w, length L and rise z, the span is
  `2a asinh(√(L² − z²) / (2a))` with `a = H/w`. For known span the
  [general catenary solver](../../marine_ops/marine_analysis/catenary/solver.py)
  finds H. The line is inextensible with uniform weight and no contact or
  distributed drag. `point_at(s)` gives coordinates from the apex at arc
  length s. Set the sag limit from clearance below the lower end.
- `assess_configuration` reports the ratio of breaking or ultimate capacity
  to amplified load for the line and each leg, including overloads. The
  line uses the larger end tension. Each straight weightless leg takes
  the apex tension divided by twice the cosine of the half-angle. The
  bridle plane follows the line tangent. Check actual padeye elevations.
- `optimize_tow` minimizes main line plus both legs over the supplied grid.
  It checks pull, gear, span, sag, both strength ratios and the normal
  bridle angle range. It raises `ValueError` if no candidate works.
  Both amplification and minimum safety factor are project inputs.

The following checks use [DNV-ST-N001, December 2023](https://www.dnv.com/energy/standards-guidelines/dnv-st-n001-marine-operations-and-marine-warranty/).

| Provision | Implemented scope |
|---|---|
| §11.12.2.8 | Compare one tug's effective continuous pull with a supplied demand. Efficiency is a fraction. |
| §11.13.3, Table 11-18 | Determine required towline breaking load from actual continuous static bollard pull. Use the other-area curve unless `benign_area=True`. One tonne-force equals 9806.65 N. |
| §11.13.3.5 | Check each leg's ultimate capacity against the requirement derived from required line strength. |
| §11.13.6.2 | Restrict optimization to the normally recommended 45°–60° included angle. |

These checks cover selected provisions outside ice. Establish the governing
load cases, route, efficiency, shallow-water corrections and deployable wire
length separately. The payout in the example is only the suspended length.
Supply any higher breaking load required by §11.13.4.7 through
`short_line_rtbl_n`. Verify all fittings, terminations, towing connections
and certificates separately. A passing result does not establish full
compliance or operational approval.

## Following current and loss of separation

In this separate case the tug holds position with zero net force and the
barge starts at rest. The 3 m/s current pushes the barge towards the tug.

```python
from digitalmodel.marine_operations.towing import Flow, simulate_tow

history = simulate_tow(
    tug_mass_kg=200_000, barge_mass_kg=2_000_000, tug_force_n=0,
    current=Flow((3, 0), 60, 1), wind=Flow((0, 0), 0, 0),
    water_density_kg_m3=1000, initial_gap_m=40, slack_gap_m=40,
    stiffness_n_m=200_000, duration_s=70,
)
assert history.contact and history.peak_tension_n == 0
assert round(history.samples[-1].time_s, 2) == 33.93
```

The surge model integrates two effective masses with equal and opposite
horizontal line forces. Tension is stiffness times the positive part of
`gap_m - slack_gap_m`. Supply effective stiffness and the hull gap at zero
extension separately from static line length. Net tug force excludes the
line. The barge drag changes with its speed. Integration stops at first
contact or the requested duration. This model omits sway, yaw, impacts,
line inertia, wave excitation, thrust control and line failure.

Run the [worked tests](../../../../tests/marine_ops/marine_engineering/test_towing.py)
with `python -m pytest tests/marine_ops/marine_engineering/test_towing.py`.
