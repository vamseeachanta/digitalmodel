# Wave and wave-plus-current loads on unit members (#5003, wave phase)

Code: `src/digitalmodel/wave_loads/`. Tests: `tests/wave_loads/`.
[Module report](../../reports/modules/wave_loads/index.html): public API, worked example, reference-case spread and code-review findings.
Method follows the wind-on-1 m² study (#4974) and the current phase
(`docs/domains/current/README.md`): one unit reference case, each code's basis,
the spread across codes, the step that causes it, and a lookup table.

## Scope

Quasi-static Morison load on a vertical circular member from the seabed to the
instantaneous surface, with waves and current in line.

- Per metre: `f = 0.5 rho Cd D |u| u + rho Cm (pi D²/4) a`.
- `u = F_k u_w + b U_c(s')` and `a = F_k (T_app/T) du_w/dt`. `F_k` is the wave
  kinematics factor and `b` the current blockage factor. `U_c(s')` is the
  current profile stretched linearly to the surface,
  `s' = d - (z + d) d / (d + eta)`.
- Base shear `F = ∫ f dz` and overturning moment about the seabed
  `M = ∫ f (z + d) dz`. The maxima over the wave cycle are found separately
  (720-point phase scan, then a bounded refinement).

## Wave kinematics (`theory.py`)

| Method | Use | Notes |
|---|---|---|
| Linear (Airy) | chart region "linear"; sensitivity rows | Wheeler stretching above still water level, or loads to still water level (`stretching="none"`) |
| Stream function, order 18 (Fenton 1988) | chart regions "Stokes 5th" and "stream function" | Fourier solution of the full nonlinear steady wave; Newton iteration with height stepping; residual < 1e-8 |
| Doppler shift | wave plus current | `(omega - k V_I)² = g k tanh kd` and `T_app = 2 pi / (omega - k V_I)`. The API effective in-line current is `V_I = 2k / sinh 2kd ∫ U_c cosh 2k(z + d) dz`. |

Table: wave-kinematics methods in the module.

`effective_inline_current` splits the integral at each tabulated depth in
`profile.speed`, including every component of a nested `SumProfile`. For a
plain callable, supply the depths of sharp changes in `breakpoints` so
adaptive sampling picks up narrow peaks. Extra depths supplement the table.
Pass finite, nonnegative depths in metres below still water. Omit the
argument when there are no extra depths. Speeds at all sampled depths,
including breakpoints within the water column, must be finite real numbers.

The Stokes 5th region is evaluated with the stream-function solution. That
solution converges to the exact steady wave that the 5th-order expansion
approximates. A separate Stokes 5th expansion is not implemented.
The dispersion relation uses the repository solver
`subsea.pipeline.free_span.wave_velocity.solve_dispersion`.

Selection-chart rule (`select_theory`), entered with the period the
basis uses (`T_app` when a current acts):

1. `H >= H_b = min(0.142 L tanh kd, 0.78 d)`: breaking. No regular-wave theory applies.
2. Ursell number `H L²/d³ > 30` or `H/H_b > 0.5`: stream function. These
   limits take precedence over steepness, because a long wave in shallow water
   is nonlinear at a low `H/(g T²)`.
3. `H/(g T²) < 0.001`: linear.
4. Otherwise: Stokes 5th.

The numeric boundaries approximate DNV-RP-C205 Fig. 3-2 and API RP 2A-WSD
Fig. 2.3.1-3. They are module rules (`module.chart.*` in the register) and
remain `to verify` until they are read against the charts.

## Code basis

Every value is in `src/digitalmodel/wave_loads/data/wave_basis_register.yml`,
with its document, edition and clause. The source documents were not
retrievable when the register was built, so every entry is `clause_status: to verify`.
A value and its clause shall be read against the project edition before design use.

| Item | DNV-RP-C205 (2010) | API RP 2A-WSD (21st ed.) / ISO 19901-1 + 19902 |
|---|---|---|
| Design wave | `Hmax = 1.86 Hs`, `T_Hmax ≈ 0.9 Tp` (Sec. 3.5.11) | site design wave |
| Theory | chart Fig. 3-2 (Sec. 3.2.1); Ursell limit 30 (Sec. 3.2.3.6) | chart Fig. 2.3.1-3 entered with `T_app` (Sec. 2.3.1b(3)) |
| Kinematics factor `F_k` | 1.0 for a long-crested design wave | API: 0.85-0.95 tropical, 0.95-1.0 extratropical (Sec. 2.3.1b(3)); ISO: caller input, the directional spreading factor of ISO 19901-1 Annex A.8.7.2 Table A.2 (values not held) |
| Cd | `C_DS(Δ) ψ(KC)`: 0.65 smooth, 1.05 rough, `ψ` by KC below 12; `ψ` at KC ≥ 12 from a figure, not held (caller input, 1.0 in the spread) | 0.65 smooth, 1.05 rough (Sec. 2.3.1b(7); ISO 19902 cl. 9.5.2) |
| Cm | 2.0 for KC < 3; `max(2.0 - 0.044 (KC - 3), 1.6 - (C_DS - 0.65))` above | 1.6 smooth, 1.2 rough; commentary KC adjustment not held |
| Current profile | tidal 1/7 power law (Sec. 4.1.4) | site-specific; slab in the spread |
| Doppler shift | yes: module rule, the API apparent period (C205 states no Doppler rule; Sec. 6.1.2.3 prefers wave/current interaction where available) | apparent period `T_app` with `V_I` (Sec. 2.3.1b(1), Fig. 2.3.1-2) |
| Current stretching | to the wave surface | to the wave surface, linear stretching (Sec. 2.3.1b(4)) |
| Current blockage | not applied to an isolated member | jacket factors 0.70-0.90; 1.0 for an isolated member |
| Combination | vector sum in the drag term | vector sum in the drag term (Sec. 2.3.1b(6)-(7)) |

Table: code basis for the wave and wave-plus-current load (all clauses to verify).

Coefficients are evaluated once per row at `KC = F_k u_m T / D`, where `u_m`
is the wave-only crest velocity at still water level. At the reference case
`KC ≈ 57`, so DNV and API give the same Cd and Cm when `ψ = 1.0` at high KC.
The DNV `ψ` curve for KC ≥ 12 is the gap. A test reproduces the formula part
(KC < 12).

## Reference case

Vertical cylinder D = 1 m, water depth 100 m, member from the seabed to the
surface, rho = 1025 kg/m³. Sea state Hs 10 m, Tp 14 s; design wave
Hmax 18.6 m, THmax 12.6 s (`1.86 Hs`, `0.9 Tp`). Surface current 1.0 m/s in
the wave direction. The chart places the design wave in the stream-function
region (`H/H_b = 0.541`, `H/(g T²) = 0.0119`, Ursell 1.1).

| Code | Surface | Variation | Theory (chart) | T used (s) | V_I (m/s) | KC | Cd | Cm | F_k | Current | Wave shear (kN) | Wave OTM (MN m) | Wave+current shear (kN) | Wave+current OTM (MN m) | Clause status |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| DNV-RP-C205 | smooth | - | stream_function -> stream_function | 13.20 | 0.961 | 57.1 | 0.650 | 1.60 | 1.00 | power_1_7 | 258.0 | 22.42 | 427.9 | 34.39 | to verify; psi input |
| DNV-RP-C205 | rough | - | stream_function -> stream_function | 13.20 | 0.961 | 57.1 | 1.050 | 1.20 | 1.00 | power_1_7 | 394.4 | 34.88 | 672.7 | 54.46 | to verify; psi input |
| API RP 2A-WSD / ISO 19901-1 + 19902 | smooth | - | stream_function -> stream_function | 13.22 | 1.000 | 57.1 | 0.650 | 1.60 | 1.00 | slab | 258.0 | 22.42 | 447.9 | 35.10 | to verify |
| API RP 2A-WSD / ISO 19901-1 + 19902 | rough | - | stream_function -> stream_function | 13.22 | 1.000 | 57.1 | 1.050 | 1.20 | 1.00 | slab | 394.4 | 34.88 | 705.3 | 55.61 | to verify |
| API RP 2A-WSD / ISO 19901-1 + 19902 | smooth | - | stream_function -> stream_function | 13.22 | 1.000 | 48.6 | 0.650 | 1.60 | 0.85 | slab | 191.3 | 16.49 | 357.5 | 27.62 | to verify |
| API RP 2A-WSD / ISO 19901-1 + 19902 | rough | - | stream_function -> stream_function | 13.22 | 1.000 | 48.6 | 1.050 | 1.20 | 0.85 | slab | 286.7 | 25.30 | 560.2 | 43.57 | to verify |
| API RP 2A-WSD / ISO 19901-1 + 19902 | rough | theory: Airy + Wheeler | stream_function -> airy | 13.22 | 1.000 | 47.7 | 1.050 | 1.20 | 1.00 | slab | 272.8 | 23.32 | 557.5 | 42.01 | to verify |
| API RP 2A-WSD / ISO 19901-1 + 19902 | rough | no Doppler shift | stream_function -> stream_function | 12.60 | 0.000 | 57.1 | 1.050 | 1.20 | 1.00 | slab | 394.4 | 34.88 | 705.5 | 57.06 | to verify |
| API RP 2A-WSD / ISO 19901-1 + 19902 | rough | current: 1/7 power law | stream_function -> stream_function | 13.20 | 0.961 | 57.1 | 1.050 | 1.20 | 1.00 | power_1_7 | 394.4 | 34.88 | 672.7 | 54.46 | to verify |

Table: reference-case spread, generated by `codes.spread_table_markdown(codes.reference_spread())`. OTM is the overturning moment about the seabed. "Wave" columns use the absolute period and no current; "wave+current" columns use `T_app`. "psi input" marks the DNV `ψ` at KC ≥ 12 taken as 1.0.

Hand checks (in `tests/wave_loads/test_wave_loads.py`), Airy with loads to still
water level, `k = 0.025658 1/m`, `a = 9.3 m`:

- drag only, Cd = 1, at the crest: `F = 0.5 rho D (omega a)²/sinh² kd (d/2 + sinh 2kd / 4k) = 230.52 kN`;
- inertia only, Cm = 1: `F = rho A g a tanh kd = 72.56 kN`;
- both moments in closed form; the module reproduces all four to 1e-9.

Further checks: the Airy + Wheeler load agrees with the existing
`wind_energy.waves.morison_pile_load` (moment within 0.1 %). The stream function
reduces to Airy for small `H` and matches the Stokes 2nd-order crest elevation
at `H = 2 m`. For a uniform current, the Doppler-shifted wave plus added current
matches the exact stream-function wave on the current (within 0.2 %).

### Spread and its cause

The spread covers the code rows. Sensitivity rows (one step varied) are excluded.

| Quantity | Min | Max | Max / min |
|---|---|---|---|
| Wave base shear (kN) | 191.3 | 394.4 | 2.06 |
| Wave OTM (MN m) | 16.49 | 34.88 | 2.12 |
| Wave + current base shear (kN) | 357.5 | 705.3 | 1.97 |
| Wave + current OTM (MN m) | 27.62 | 55.61 | 2.01 |

Table: reference-case spread across code rows (`codes.spread_summary`).

| Step (others fixed; wave + current, API rough unless stated) | Shear ratio | Moment ratio |
|---|---|---|
| Current: wave + current / wave only | 1.788 | 1.594 |
| Roughness: Cd/Cm 1.05/1.2 over 0.65/1.6 | 1.575 | 1.584 |
| Theory: stream function / Airy + Wheeler | 1.265 | 1.324 |
| Kinematics factor: 1.0 / 0.85 | 1.259 | 1.276 |
| Current profile: slab / 1/7 power law | 1.048 | 1.021 |
| Doppler: with / without | 1.000 | 0.975 |
| Coefficient rule: DNV rough (1/7 profile) / API rough (slab) | 0.954 | 0.979 |

Table: spread by step for the reference case (`codes.spread_by_step`).

The current adds the largest step: drag on `|u_w + U_c|(u_w + U_c)` grows with
the cross term `2 u_w U_c`, so 1.0 m/s on a 5.9 m/s crest velocity raises the
base shear by 79 %. Roughness and the kinematics factor follow. The kinematics
factor enters squared in drag. `F_k` = 1.0 over 0.85 gives 1.376 on the
wave-only base shear (drag dominant, `1/0.85² = 1.384`). With current the ratio
is 1.26, because `F_k` does not scale the current. The theory step is 1.27 to 1.32,
because the stream-function crest (10.51 m above still water level) and its crest
velocity (5.88 m/s) exceed the Airy + Wheeler values (9.30 m, 4.69 m/s).
The codes do not disagree on the coefficients at this KC. The spread comes from
the kinematics factor, the marine-growth state, and the current profile the
analyst chooses. The DNV ψ at KC ≥ 12 is not held, so the DNV rows rest on an
input of 1.0.

### Static and dynamic

This phase covers quasi-static Morison loads from a regular design wave.
Dynamic amplification, the OrcaFlex check of mean, peak and dynamic response,
irregular-sea statistics, slamming and ringing are not established. They need
an OrcaFlex model of the unit member, which is not available in this phase.

## Lookup table

`wave-unit-member-lookup.csv` contains 168 rows and is regenerated by
`python -m digitalmodel.wave_loads.lookup <out.csv>`. Tests check the grid and
the breaking rows, and regenerate five sample rows against the committed file.

- Rows: wave height (2 to 30 m) × period (6 to 16 s) × water depth (25, 50,
  100, 200 m). Wave only, `F_k = 1.0`, no current.
- Chart columns: region, method, `H/H_b`, Ursell number, wavelength and crest
  elevation, crest velocity.
- Load columns (maxima over the cycle, D = 1 m, rho = 1025 kg/m³):
  drag only with Cd = 1 (scale by `Cd × D`); inertia only with Cm = 1 (scale by
  `Cm × D²`); combined smooth (Cd 0.65, Cm 1.6) and rough (Cd 1.05, Cm 1.2).
  Drag and inertia peak at different phases. The combined columns are therefore
  not the sum of the single-term columns.
- Breaking rows (55 of 168) keep the chart values and leave the loads blank.
  The method column reads `none` for them.

Limits of use:

- vertical member, waves and current in line, D/L small (no diffraction;
  MacCamy-Fuchs applies above about D/L = 0.2);
- regular design wave, quasi-static. There is no dynamic amplification,
  slamming, shielding or irregular-sea statistics;
- the stream-function order is 18. Over the grid, order 18 and order 26 loads
  differ by at most 0.4 %, with the largest difference at `H/H_b` above 0.95;
- Cd and Cm are constant over the member. They are evaluated at the
  still-water KC. Below the crest, KC falls, and DNV Cd/Cm would vary with depth;
- for a current, use the code rows (`codes.evaluate`) rather than the table;
- the table checks the order of magnitude of a design answer. It does not
  replace a project wave and coefficient basis.

### Worked-job check

The table is checked against R. G. Dean, *Evaluation and Development of Water
Wave Theories for Engineering Application*, U.S. Army CERC Special Report
No. 1 (1974), a public-domain report with stream-function force tables and
worked examples. Test: `tests/wave_loads/test_dean_worked_job_5003.py`.
`lookup.dean_scales(H, T, h)` converts the four single-term columns to Dean's
dimensionless form (`F_D' = F_D / (rho (H/T)² h / 2)`,
`F_I' = F_I / (rho pi (H/T²) h / 4)`, moments with one more `h`).

| Check | Dean (1974) | Module | Difference |
|---|---|---|---|
| Example 7-a (H 44 ft, T 10 s, h 160 ft), generator, `F_D'` | 5.04 (stream-function solution) | 5.041 | +0.03 % |
| Example 7-a, committed CSV rows H 10 and 15 m, T 10 s, d 50 m, linear in H | 5.04 | 4.890 | -3.0 % (Dean's own interpolation: +3.4 %) |
| Case 7-B (h/L0 0.2, H/L0 0.06247), `L/L0` | 0.931 | 0.931 | 0.0 % |
| Case 7-B, `F_D'` / `M_D'` at the crest | 8.601 / 6.988 | 8.598 / 6.986 | -0.03 % / -0.03 % |
| Case 7-B, `F_I'` / `M_I'`, total acceleration Du/Dt, θ = 10° to 140° | e.g. 13.607 / 7.879 at 75° | 13.607 / 7.880 | within 0.1 % |
| Case 7-B, Du/Dt continuous peaks (`F_I'` at 67.3°, `M_I'` at 56.2°) over Dean's largest tabulated values (75°, 50°) | 13.607 / 8.352 | 13.737 / 8.428 | +1.0 % / +0.9 % |
| Case 7-B, table inertia maxima (local du/dt) over Du/Dt continuous peaks | 13.737 / 8.428 (module, Du/Dt) | 14.258 / 8.830 | +3.8 % / +4.8 % |
| Example 1 (H 31.78 ft, T 20 s, h 41 ft, breaking) | 242.39 (`F_D'`) | no convergence | not tabulated |

Table: wave lookup table and generator against Dean (1974), dimensionless.

- The drag columns reproduce Dean's stream-function values.
- The inertia columns use the local acceleration du/dt at a fixed point.
  Dean uses the total acceleration Du/Dt. With Du/Dt the module reproduces
  Dean's inertia force and moment. The table therefore holds du/dt inertia,
  3.8 % (force) and 4.8 % (moment) above Dean's Du/Dt peaks for Case 7-B,
  continuous peak against continuous peak (14.258 / 13.737, 8.830 / 8.428).
  Against Dean's largest tabulated value the table is 4.8 % and 5.7 % higher;
  Dean's phases sample 50° and 75° and miss the Du/Dt peaks near 67° (force)
  and 56° (moment), which add about one percentage point.
  This module does not establish which acceleration a code requires; the
  project code basis governs.
- Case 7-B: Dean's tables do not print `H/L0`. The value 0.06247 is the height
  whose crest gives Dean's `eta/H` = 0.593. Dean's column printed "130.0"
  matches θ = 140° in every row (`eta/H` -0.345 and all forces), so it is read as 140°.
- Example 1 is a breaking wave (`H/h` = 0.775). The order-18 solver does not
  converge there; the generator writes "no convergence" and no load. Orders
  19 to 30 do not converge either: most raise, and the few that return a value
  (which orders depends on the NumPy build and platform) carry the module's
  `StreamFunctionOrderWarning` "not converged". Those values (`F_D'` about
  386 to 430, `F_I'` 451 to 742) change with the order and do not approach
  Dean's 242.39 and 113.47, so that wave is outside the table.

See [combined environmental loads](../environmental-loads/combined-loads.md) for unit flow profiles and the seven wind-wave-current combinations.

See [code spread](code-spread.md) for the same member run through the `code_sensitivity` framework (DNV-RP-C205, API RP 2A-WSD and ISO 19902), with Cd and Cm by KC, the kinematics factor and current blockage separated into physics and convention.

## Continual improvement

Compare the Doppler shift against measured waves and depth-resolved currents
when paired observations become available.
