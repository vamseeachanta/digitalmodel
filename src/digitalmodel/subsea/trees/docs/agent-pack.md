# Subsea tree knowledge pack

Engineering calculations (EC) · source revision `2c4265fc3` · screening

## 1. Purpose and scope

Check both production and annulus rates before passing a tree outlet to a gathering model.
A pressure rating alone cannot establish flow capacity. Equipment selection also needs
the equipment exposure range including ambient temperature, a qualified pressure for X/Y equipment and a sourced catalogue entry.

## 2. Inputs and outputs

| Public symbol | Inputs and result | Source |
| --- | --- | --- |
| `TreeRatingResult` | Pressure margin (psi), utilisation and envelope flags | [src/digitalmodel/subsea/trees/design_checks.py:L90-L121] |
| `select_rated_working_pressure` | Design psi to smallest covering discrete rating in psi | [src/digitalmodel/subsea/trees/design_checks.py:L124-L143] |
| `tree_rating_check` | Design and rated psi, class and exposure range (°F) to combined result | [src/digitalmodel/subsea/trees/design_checks.py:L146-L222] |
| `BoreCapacity` | Positive velocity (m/s) and rate (m³/s) ceilings | [src/digitalmodel/subsea/trees/flow_capacity.py:L30-L39] |
| `bore_capacity` | Diameter (m), density (kg/m³) and SI coefficient to port limits | [src/digitalmodel/subsea/trees/flow_capacity.py:L42-L54] |
| `FlowHandoff` | Two rates (m³/s), outlet pressure (Pa) and joint capacity flag | [src/digitalmodel/subsea/trees/flow_capacity.py:L58-L64] |
| `flow_handoff` | Rates, capacities and pressure budget (Pa) to unchanged rates and remaining pressure | [src/digitalmodel/subsea/trees/flow_capacity.py:L67-L92] |
| `liquid_critical_drop` | Absolute inlet and vapour psi, recovery and critical factors to limiting psi | [src/digitalmodel/subsea/trees/pressure_control.py:L59-L92] |
| `liquid_critical_drop_with_fittings` | Absolute inlet and vapour psi, FLP, Fp and critical factor to limiting psi | [src/digitalmodel/subsea/trees/pressure_control.py:L95-L129] |
| `liquid_critical_pressure_ratio` | Absolute vapour and critical pressure to FF | [src/digitalmodel/subsea/trees/pressure_control.py:L132-L147] |
| `reducer_resistance_coefficient` | Valve size and pipe bore (same unit) and position to concentric reducer K | [src/digitalmodel/subsea/trees/pressure_control.py:L164-L178] |
| `bernoulli_coefficient` | Valve size and pipe bore (same unit) to KB | [src/digitalmodel/subsea/trees/pressure_control.py:L181-L187] |
| `piping_geometry_factor` | Fitting K sum, full-travel Cv and valve size (in) to Fp | [src/digitalmodel/subsea/trees/pressure_control.py:L214-L222] |
| `combined_recovery_factor` | FL, inlet K plus KB1, full-travel Cv and valve size (in) to FLP | [src/digitalmodel/subsea/trees/pressure_control.py:L225-L236] |
| `trim_cv` | Full Cv, travel fraction and characteristic to effective Cv | [src/digitalmodel/subsea/trees/pressure_control.py:L239-L260] |
| `valve_pressure_drop` | U.S. gal/min, Cv and specific gravity to loss in psi | [src/digitalmodel/subsea/trees/pressure_control.py:L263-L275] |
| `series_pressure_drop` | Common U.S. gal/min, valve coefficients and specific gravity to total loss in psi | [src/digitalmodel/subsea/trees/pressure_control.py:L278-L288] |
| `ChokeFlow` | U.S. gal/min, effective differential (psi) and regime | [src/digitalmodel/subsea/trees/pressure_control.py:L292-L297] |
| `liquid_choke_flow` | Absolute pressures, Cv, specific gravity and limiting psi to capped flow | [src/digitalmodel/subsea/trees/pressure_control.py:L300-L317] |
| `TreeEntry` | Equipment geometry (m), mass (kg), rating (Pa), range (°C) and source | [src/digitalmodel/subsea/trees/tree_catalog.py:L40-L102] |
| `TreeCatalog` | Immutable collection with unique keys | [src/digitalmodel/subsea/trees/tree_catalog.py:L105-L139] |
| `TreeCatalog.get` | Stable key to one entry or KeyError | [src/digitalmodel/subsea/trees/tree_catalog.py:L119-L124] |
| `TreeCatalog.select` | Orientation, minimum bore (m) and pressure (Pa) to matching entries | [src/digitalmodel/subsea/trees/tree_catalog.py:L126-L139] |

Table 1. Public definitions and their implementation.

## 3. Method and governing sources

`design_checks.py` equations (3)–(6) compare the well envelope with the selected class
and report rated minus design pressure. Convert catalogue Pa and °C to psi and °F first.
`flow_capacity.py` uses velocity C/√ρ and circular bore area. Supply C in
(m/s)√(kg/m³) from a qualified basis. The package supplies no default.
For turbulent liquid, `pressure_control.py` cites Emerson, *Control Valve Handbook*,
sixth edition §5.8.3 for Cv and Fisher, *Control Valve Sourcebook — Oil & Gas*
(2013), p. 3-5 for the no-fittings differential FL²(P₁ − FF Pv).
With attached fittings the same page gives (FLP/Fp)²(P₁ − FF Pv). FLP and Fp come
from fitting K values (pp. 3-4–3-5, N2 = 890 for inches), or the caller supplies
them. FF = 0.96 − 0.28√(Pv/Pc) is from p. 3-4.

## 4. Worked examples and regression examples

Use the synthetic inputs in
`tests/subsea/trees/test_flow_capacity.py::test_capacity_uses_explicit_si_coefficient`.
With C = 20 in SI units and density 100 kg/m³, the velocity ceiling is 2 m/s.
Production and annulus diameters of 1 and 0.5 m give limits π/2 and π/8 m³/s.
In `tests/subsea/trees/test_flow_capacity.py::test_handoff_preserves_separate_ports_and_pressure`,
1 and 0.1 m³/s meet both limits and 1000 − 200 = 800 Pa remains.
Raising the annulus rate alone to 0.5 m³/s exceeds π/8 despite spare production capacity.

## 5. QA gates and executable checks

Run `python -m pytest tests/subsea/trees tests/docs/test_routed_pack_functions.py`.
Check the single-bore rejection (G0), outlet pressure and flag (G1), both area
calculations (G2) and the registry and source locators (G5).

## 6. Known failure modes and pitfalls

A missing annulus capacity requires zero annulus rate. A supplied drop larger than
inlet pressure raises ValueError. An over-limit rate survives in the handoff, so
consumers must inspect `within_capacity` before using either stream.

## 7. Lessons log

The annulus example isolates the failure that a combined-rate comparison would miss.
An oilfield C value copied without unit conversion changes both limits.

## 8. Ownership

The subsea maintainer owns the implementation. The equipment engineer supplies
the source, pressure margin, trim factors and velocity basis. Independent review is pending.

## 9. Dependencies and implementation inventory

`digitalmodel.common.limits.within_limit` compares the port rates. The field
workflow consumes the handoff and applies jumper losses separately
[src/digitalmodel/subsea/trees/__init__.py:L19-L25].

## 10. Coverage and open items

NOT_EVALUATED — equipment certification, API 6A/17D class verification against
a specified edition, API RP 14E coefficient selection, sand erosion, cavitation
damage and transient multiphase response. These require evidence beyond the screens.
