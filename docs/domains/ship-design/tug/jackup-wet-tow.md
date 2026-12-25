# Jackup wet tow with one tug or two

**Two tugs are needed in this invented example.** Either arrangement can tow
the jackup. If one line parts, the single tug regains control 10 minutes
after the rig reaches the hazard. With two independent lines, the surviving
tug holds with 1,620 m to spare.

Use two when the single tug fails a pull, line or recovery check **and**
the pair passes all three, including control by one surviving tug before
contact. If the weather window is too short or the stability basis falls
short, neither arrangement passes. These are screening decisions for the
specified alternatives. Operational approval is **not established**.

| Check | One advanced tug | Two ordinary tugs |
|---|---:|---:|
| Total continuous bollard pull (BP) | 100 tf | 2 × 55 = 110 tf |
| Transit margin above 80.71 tf rated BP | +19.29 tf | +29.29 tf |
| Intact hold margin above 41.59 tf rated BP | +58.41 tf | +68.41 tf |
| Effective pull still connected after parting | 0 tf | 44 tf |
| Time from parting to control | 40 min to reconnect and arrest | 3 min to arrest |
| Time margin to contact at 30 min | −10 min | +27 min |
| Distance margin at response | −600 m | +1,620 m |
| Effective pull margin over 33.27 tf once in control | +46.73 tf, too late | +10.73 tf |
| Result | Fails on time | Passes this screen |

Table 1. A positive margin means capacity or time remains. Negative distance
measures the shortfall assuming uninterrupted drift. All forces are in
tonnes-force (tf) unless marked otherwise.

## Hand calculation

The three-leg jackup travels west at 1 m/s over ground. Wind, current and
wave drift point east. The hull and deck expose 600 m² and each raised leg
adds 200 m². With unit shape and height factors the total is 1,200 m².
Submerged frontal area is 200 m² with unit drag coefficient.

- **Transit.** Relative wind is 15 + 1 = 16 m/s and relative current is
  0.5 + 1 = 1.5 m/s. Half the density (air 1.222 kg/m³ per DNV-OS-C301,
  April 2011, Ch. 2 Sec. 1 B101; sea water 1,025 kg/m³) times area gives 0.7332 and 102.5 kN
  per (m/s)² respectively. Wind and water loads are 187.6992 and 230.625 kN.
  With 48 m beam, reflection coefficient 0.75 and significant wave height
  Hs = 2 m, wave force is 1.025 × 48 × (0.75 × 2)² / 8 = 13.8375 tf.
  Total pull is (187.6992 + 230.625) / 9.80665 + 13.8375 = 56.49 tf.
  At 70% delivery the required rating is 80.71 tf.
- **Hold.** At zero ground speed the loads are 164.97 kN, 25.625 kN and
  13.8375 tf, totalling 33.27 tf. At 80% delivery this requires 41.59 tf
  rated. One ordinary tug delivers 55 × 0.8 = 44 tf. The comparison uses
  unrounded loads. The pull basis is [DNV-ST-N001, December 2023](https://www.dnv.com/energy/standards-guidelines/dnv-st-n001-marine-operations-and-marine-warranty/)
  §11.12.2 and the [existing force model](../../../../src/digitalmodel/tug/bollard_pull.py).
  It treats flows as adverse for pull and retains the zero-speed wave term
  at low tow speed. Additional hull resistance and yaw are outside the model.
- **After parting.** The [constant drift model](../../../../src/digitalmodel/data_systems/drift_trajectory.py)
  gives 0.5 + 0.02 × 15 = 0.8 m/s east. Add an independently assumed wave
  velocity of 0.2 m/s east. The track is 090° at 1 m/s, so 1,800 m along
  the track takes 30 min. Free drift continues until the response time,
  including pickup and stopping. Contact at exactly that time fails.
  The amount of slowing under partial restraint is **not established**.
  No extra time is credited for it.
- **Window.** Under DNV-ST-N001 §§2.6.2.1 and 2.6.9.2–3 the assumed alpha
  of 0.8 reduces the forecast ceilings from 2 to 1.6 m Hs and from 15 to
  12 m/s wind. Seven consecutive two-hour intervals meet both limits.
  The 36 km route takes 10 h. With 2 h contingency the required window is
  12 h against 14 h available, a 2 h surplus. Missing intervals break the
  window. Alpha selection for an actual forecast lead time is **not established**.
- **Stability.** The example assumes separate checks cover 70 kn intact
  and 50 kn damaged under the [2009 IMO MODU Code](https://wwwcdn.imo.org/localresources/en/KnowledgeCentre/IndexofIMOResolutions/AssemblyDocuments/A.1023%2826%29.pdf)
  §§3.2.4.1 and 3.4.2. These wind speeds describe the check basis only.
  Actual stability is **not established** without the unit's stability study.

## Main and emergency lines

Each tug has its own main and emergency lines. The example uses
[the existing DNV class check](../../../../src/digitalmodel/tug/towline.py)
at each tug's full rating. The required minimum breaking load (MBL) is
the design load times the class factor K. For these two ratings,
K = 2.625 − BP × 9.80665 / 1,600 under DNVGL-RU-SHIP, July 2020,
Pt.5 Ch.10 Sec.11 [3.6.3]. The assumed amplifications are 1.20 on the
main line and 1.25 for emergency pickup.

| Per tug | Advanced | Ordinary |
|---|---:|---:|
| Selected MBL for each line | 300 tf | 180 tf |
| K | 2.0121 | 2.2879 |
| Main / emergency design load | 120 / 125 tf | 66 / 68.75 tf |
| Main / emergency required MBL | 241.45 / 251.51 tf | 151.00 / 157.29 tf |
| Main / emergency available safety factor | 2.50 / 2.40 | 2.73 / 2.62 |
| Combined stiffness at rated pull | 236.64 kN/m | 186.81 kN/m |

Table 2. Available safety factor is selected MBL divided by design load.

For either line take 400 m payout, 0.2 kN/m submerged weight, level ends
and axial rigidity EA = 100,000 kN. Elastic compliance is 400/100,000 =
0.004 m/kN. For horizontal pull H in kN, set q = 40/H. Differentiating
the [free catenary span](../../../../src/digitalmodel/marine_operations/towing/towline_analysis.py)
gives geometric compliance 10 × (asinh(q) − q/√(1 + q²)) m/kN.
At H = 980.665 and 539.36575 kN this adds 0.00022586 and 0.00135290 m/kN
respectively. Invert the summed compliance for the stiffness in Table 2.
This diagnostic excludes bottom contact and dynamic line response.
Full gear and pickup suitability under DNV-ST-N001 §§11.13.3 and 11.13.13
is **not established** without equipment data and a recovery plan.

## Reproduce the example

All equipment, weather, timing and route inputs are invented. The reference
position and date only initialise the constant flow. Ratings use assumed
power factors of 0.0125 and 0.011 tf/kW.

```python
from dataclasses import replace
from datetime import datetime

from digitalmodel.data_systems.drift_trajectory import ConstantDriftCase
from digitalmodel.tug.bollard_pull import WindPart, bollard_pull
from digitalmodel.tug.jackup_wet_tow import Line, Tug, WetTow, compare_wet_tow

tow = WetTow(
    wind_parts=(WindPart(600, 1, 1),) + (WindPart(200, 1, 1),) * 3,
    bow_area_m2=200, drag_coefficient=1, beam_m=48,
    reflection_coefficient=0.75, hs_m=2,
    flow=ConstantDriftCase(
        longitude_deg=0, latitude_deg=0, release_time=datetime(2026, 1, 1),
        duration_s=600, time_step_s=60, current_east_m_s=0.5,
        current_north_m_s=0, wind_east_m_s=15, wind_north_m_s=0,
        wind_drift_factor=0.02,
    ),
    wave_east_m_s=0.2, wave_north_m_s=0, hazard_distance_m=1800,
    route_m=36_000, speed_m_s=1,
)
wire = Line(mbl_t=300, dynamic_factor=1.2, length_m=400,
            weight_n_m=200, ea_kn=100_000)
advanced = Tug(
    bp_t=bollard_pull(8000, "asd", 0.0125).bp_ahead_t,
    transit_efficiency=0.7, hold_efficiency=0.8, response_min=40,
    main=wire, emergency=replace(wire, dynamic_factor=1.25),
)
ordinary = replace(
    advanced, bp_t=bollard_pull(5000, "conventional", 0.011).bp_ahead_t,
    response_min=3, main=replace(wire, mbl_t=180),
    emergency=replace(wire, mbl_t=180, dynamic_factor=1.25),
)
result = compare_wet_tow(
    tow, single=advanced, pair=ordinary, forecast=[(1.6, 12)] * 7,
    step_h=2, hs_alpha=0.8, wind_alpha=0.8, contingency_h=2,
    intact_verified_kn=70, damaged_verified_kn=50,
)
print(result.decision, result.drift, result.window)
for option in (result.single, result.pair):
    print(option.transit_margin_t, option.hold_margin_t, option.remaining_pull_t,
          option.time_margin_min, option.clearance_m, option.recovery_margin_t)
    for line in (option.main, option.emergency):
        print(line.load.required_mbl_t, line.available_factor, line.combined_kn_m)
```
