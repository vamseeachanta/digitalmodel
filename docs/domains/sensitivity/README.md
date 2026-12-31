# Input sensitivity

**12 calculations, 215 input curves and 2,150 perturbations.**
Each calculation links to its line plot. The first case for each calculation is the reference.
Each row identifies the input with the largest absolute percentage change in the
primary result over all ten steps. Ties share the lead. The response class describes
that input. Each CSV gives the class for every input, including those with no effect.
The state columns record available verdicts, governing checks and solver notes.

| Plot and data | Case | Primary result | Baseline | Response | Dominant input | At −10% | At +10% |
|---|---|---|---:|---|---|---:|---:|
| [stability_weight](stability_weight.png) · [CSV](stability_weight.csv) | lateral | Supplied / required weight | 1.14286 | hyperbolic | `gamma_sc` | +12.54 | -10.03 |
| [cathodic_protection_anode_design](cathodic_protection_anode_design.png) · [CSV](cathodic_protection_anode_design.csv) | stand-off | Anode count | 137 | nonlinear | `code_values.values.design_driving_voltage_v` | +10.95 | -9.49 |
| [cathodic_protection_anode_design](cathodic_protection_anode_design.png) · [CSV](cathodic_protection_anode_design.csv) | flush | Anode count | 195 | nonlinear | `code_values.values.design_driving_voltage_v` | +11.28 | -8.72 |
| [sn_fatigue_life](sn_fatigue_life.png) · [CSV](sn_fatigue_life.csv) | library | Life factor | 0.481647 | nonlinear | `stress_histogram[2].stress_range_mpa` | +12.92 | -14.57 |
| [sn_fatigue_life](sn_fatigue_life.png) · [CSV](sn_fatigue_life.csv) | synthetic curve | Life factor | 0.882857 | nonlinear | `code_values.values.log10_a2` | -94.92 | +88.38 |
| [semisub_heave](semisub_heave.png) · [CSV](semisub_heave.csv) | damped | Peak heave RAO (m/m) | 1.19132 | nonlinear | `members[2].z_bottom_m` | +52.79 | -23.37 |
| [semisub_stability](semisub_stability.png) · [CSV](semisub_stability.csv) | flooded | Damaged GM (m) | 3.56834 | nonlinear | `columns_m.spacing_trans` | -35.94 | +39.89 |
| [mudmat_bearing_capacity](mudmat_bearing_capacity.png) · [CSV](mudmat_bearing_capacity.csv) | drained | Vertical capacity (kN) | 13302.5 | nonlinear | `friction_angle_deg` | -30.65 | +47.16 |
| [mudmat_bearing_capacity](mudmat_bearing_capacity.png) · [CSV](mudmat_bearing_capacity.csv) | undrained | Vertical capacity (kN) | 6850.58 | nonlinear | `width_b_m` | -13.08 | +13.31 |
| [jtube_pull_in](jtube_pull_in.png) · [CSV](jtube_pull_in.csv) | installation | Top tension (kN) | 64.6404 | linear | `back_tension_kn` | -8.19 | +8.19 |
| [scatter_workability](scatter_workability.png) · [CSV](scatter_workability.csv) | interpolated | Operable share (%) | 64.7059 | nonlinear | `limits.Tp[1]` | +45.45 | +0.00 |
| [scatter_workability](scatter_workability.png) · [CSV](scatter_workability.csv) | interpolated | Operable share (%) | 64.7059 | nonlinear | `limits.Hs[1]` | +0.00 | +45.45 |
| [weather_window](weather_window.png) · [CSV](weather_window.csv) | persistence | Usable time (%) | 60 | nonlinear | `time_step_hours` | -100.00 | +0.00 |
| [weather_window](weather_window.png) · [CSV](weather_window.csv) | persistence | Usable time (%) | 60 | nonlinear | `hs_limit_m` | -100.00 | +33.33 |
| [weather_window](weather_window.png) · [CSV](weather_window.csv) | persistence | Usable time (%) | 60 | nonlinear | `required_duration_hours` | +0.00 | -100.00 |
| [casing_kick_tolerance](casing_kick_tolerance.png) · [CSV](casing_kick_tolerance.csv) | vertical | Influx volume (bbl) | 75.1409 | hyperbolic | `pore_emw_at_bottom_ppg` | +118.53 | -93.13 |
| [decline_and_eur](decline_and_eur.png) · [CSV](decline_and_eur.csv) | exponential | Recovery (bbl) | 973672 | nonlinear | `monthly_oil_rate_bopd[7]` | -20.63 | +26.14 |
| [decline_and_eur](decline_and_eur.png) · [CSV](decline_and_eur.csv) | harmonic | Recovery (bbl) | 1.39456e+06 | nonlinear | `monthly_oil_rate_bopd[7]` | -12.77 | +14.95 |
| [cash_flow_value](cash_flow_value.png) · [CSV](cash_flow_value.csv) | annual | NPV (index units) | 20 | linear | `cash_flows[0]` | +50.00 | -50.00 |

The last two columns are relative changes in the result (%), including for results
that are already percentages. A negative input multiplied by 1.10 becomes more negative.
Indices start at zero. Each plot joins the sampled points through the baseline.
The lines between samples do not locate thresholds. Compare magnitudes using the
axis labels or the tables. Each panel has its own vertical scale.

## Reproduction and scope

Run `python scripts/sensitivity/sweep.py` from the repository root with Python 3.12
and the digitalmodel test environment. The script reads the [map](../sensitivity-map.yaml)
and [fixed inputs](inputs.yaml). It changes one numeric value at a time, including
each bin, coordinate, observation and signed flow. Dates, labels, methods, editions
and other categories stay fixed within each case. These are synthetic examples.
Field provenance, applicable design ranges and joint uncertainty are not established.

For input change x and result change y, both in percent, the script uses
`y = 100 × (result − baseline) / baseline`. A linear trace follows `y = a x`
(including zero slope). A hyperbolic trace follows `y = x / (c + d x)`
with no pole in the interval. Changes below 1e-10 percentage points are reported as zero.
Endpoint fits must reproduce every sample to
`1e-8 + 1e-6 × max(abs(y))` percentage points. Other curves, including steps,
are nonlinear. These classifications apply only to the sampled interval.

## Reading the cases

- Pipeline weight compares supplied and required submerged weight. The initial penetration
  basis is assumed for this example.
- Anode counts include rounding and the governing mass or current check. The flush case
  derives half-width in place of an independent radius. The synthetic capacity and voltage
  supplement the phase inputs. Each shared field varies once.
- The S–N life factor is allowable damage divided by design-life damage. The library case
  uses the weld quick check. The separate synthetic curve passes corrected bins through
  the library curve and Miner damage functions. Varying one coefficient can break continuity
  at the knee. The synthetic coefficients carry no standard or project qualification.
- Heave uses the largest damped response sampled from 5 to 30 s in 0.5 s steps.
  Stability uses the flooded equilibrium and also reports intact GM. Tank boxes use
  usable fraction and flooded spaces use permeability. The table records trim, ballast
  and centreline assumptions from the solver.
- Mudmat capacity includes the sliding result separately. The two soil conditions use
  different strength inputs. J-tube bending utilisation accompanies top tension. The
  arc entry and preceding straight share one tangent so the path stays continuous.
- Scatter bins use the interpolated height limit. Weather windows require consecutive
  samples. Target workability affects the verdict. The casing screen checks shoe margin
  independently of influx volume and reports the minimum-volume verdict.
- Recovery includes calendar-month production, then the refitted Arps forecast at
  monthly intervals using 365.25 days per year. The first rate below the limit is excluded.
  The horizon counts forecast months only.
- Annual cash flows are dimensionless. Period zero is undiscounted. The calculation uses
  digitalmodel's `field_development.economics._numpy_financial_metrics` for periodic NPV.
  For comparison with the mapped `worldenergydata.fdas.core.financial.calculate_npv`,
  use the annual period and divide the discount rate in percent by 100.
