# Morison drag and inertia: how far DNV-RP-C205, API RP 2A-WSD and ISO 19902 lie apart

For the worked jacket-leg case the maximum base shear is 118.4 kN under
DNV-RP-C205 and 76.8 kN under API RP 2A-WSD and ISO 19902, a ratio of 1.54.
Physics accounts for a factor of 1.31: DNV Cd and Cm follow KC, and at KC 9.6
they exceed the API storm values. Convention accounts for a factor of 1.18:
the API/ISO kinematics factor of 0.95 and current blockage factor of 0.80.
ISO 19902 holds the API values, so these two codes give the same result.
The comparison does not say which code to use, and it includes no member
resistance check.

## Runner

`code_sensitivity("morison_member", inputs, code)` runs one vertical cylinder,
from the seabed to the surface, through three codes:

| Code label | Cd and Cm | Kinematics factor F_k | Current blockage b |
|---|---|---|---|
| `DNV-RP-C205 (2010)` | `C_DS(Δ) ψ(KC)` and `C_M(KC, C_DS)` | 1.0 (long-crested design wave) | none held; 1.0 applied |
| `API RP 2A-WSD (21st ed.)` | storm values, smooth 0.65 / 1.6, rough 1.05 / 1.2 | input, checked against the range for the storm type | by structure, from the register table |
| `ISO 19902 with ISO 19901-1` | the same values as API | the same range | the same rule as API |

Table: what changes between rows. Values come from
`src/digitalmodel/wave_loads/data/wave_basis_register.yml` and
`src/digitalmodel/current_loads/data/current_basis_register.yml`.

The functions called are `wave_loads.coefficients` (`dnv_coefficients`,
`api_coefficients`, `iso_coefficients`), `current_loads.codes`
(`dnv_cd_steady`, `dnv_cd_reynolds_check`) and
`wave_loads.loads.morison_member_load`. The runner adds no code rule.

Inputs: `diameter_m`, `water_depth_m`, `wave_height_m`, `wave_period_s`,
`current_speed_ms` (uniform and in line), `roughness_m` (k, used by DNV),
`surface` (`smooth` or `rough`, used by API and ISO), `storm_type`,
`kinematics_factor` (API and ISO), `structure` (a key of the blockage table),
`stretching` (`wheeler` or `none`) and `psi_high_kc`.

The runner refuses inputs that contradict one another or fall outside the
model:

- a `smooth` surface with k/D > 1e-2, or a `rough` surface with k/D < 1e-4;
- F_k outside the API and ISO range for the storm type (0.85 to 0.95 for
  tropical storms, 0.95 to 1.0 for extratropical storms);
- a breaking wave;
- D/L > 0.2, where diffraction governs and Morison's equation does not apply.

The following are held common, so they cause no spread:

- the Airy wave;
- no Doppler shift (both codes apply one; its effect on base shear is 1.000
  in the [wave README](README.md) step table);
- the uniform current;
- ρ = 1025 kg/m³;
- Cd and Cm evaluated once at the still-water-level KC.

The value is quasi-static: there is no dynamic amplification, shielding or
slamming.

Each row reports these steps: crest velocity at still water level, F_k, b, KC,
Re, Cd, Cm, drag-only base shear, inertia-only base shear and overturning
moment. The DNV row also reports C_DS and ψ.

## Worked case

The member is a jacket leg, D = 1.5 m, with marine growth k = 0.02 m
(Δ = 0.0133, rough), in water depth d = 40 m. The regular wave has H = 5 m and
T = 9 s, with Wheeler stretching, and a uniform current of 0.6 m/s acts in line.
The storm is extratropical, so F_k = 0.95 for API and ISO. The jacket has four
legs and is loaded end-on, so b = 0.80. Run
`python examples/code_sensitivity/morison_spread.py` from the repository root to
regenerate the [HTML report](code-spread-example.html), which uses the #5645
report builder with API as the chosen code. The sign-off cells are blank.

| Step | DNV-RP-C205 | API RP 2A-WSD / ISO 19902 |
|---|---:|---|
| Crest velocity at still water level (m/s) | 1.6054 | 1.6054 |
| F_k | 1.00 | 0.95 |
| b | 1.00 | 0.80 |
| KC | 9.632 | 9.151 (reported, not used) |
| Re | 2.78e6 | 2.53e6 |
| Cd | 1.290 (C_DS 1.05 × ψ 1.229) | 1.05 |
| Cm | 1.708 | 1.2 |
| Drag-only base shear (kN) | 94.8 | 61.4 |
| Inertia-only base shear (kN) | 73.5 | 49.1 |
| Base shear (kN) | **118.4** | **76.8** |
| Overturning moment about the seabed (MN m) | 3.15 | 2.06 |

Table: the worked case, one row per step. The drag and inertia maxima occur at
different phases, so the base shear is not their sum.

The working is written out in `tests/code_sensitivity/test_morison_codes.py`.
The tests use closed forms for an Airy wave with a uniform current:

- `S2 = (ωa)²/sinh²kd (d/2 + sinh 2kd/4k)`;
- `S1 = ωa/k`;
- `SI = g a tanh kd`;
- the factor `(1 + a cos θ/d)` for Wheeler stretching.

The tests reproduce KC, Re, Cd and Cm to 1e-9 and each base shear to 1e-7, both to
still water level and with Wheeler stretching.

## Where the spread comes from

Each step below changes one item, starting from API. The ratio is the
change in base shear.

| Step | Kind | Base shear (kN) | Step ratio |
|---|---|---:|---:|
| API RP 2A-WSD / ISO 19902 | - | 76.8 | 1.000 |
| F_k 0.95 → 1.0 | convention | 81.4 | 1.060 |
| b 0.80 → 1.0 | convention | 91.7 | 1.126 |
| Cd 1.05 → 1.290 (KC 9.6) | physics | 106.8 | 1.165 |
| Cm 1.2 → 1.708 (KC 9.6) | physics | 118.4 | 1.109 |

Table: spread by step for the worked case. If the coefficients change first,
the steps are 1.307, then F_k 1.058, then b 1.115. The steps interact, because
drag is quadratic in the summed velocity.

**Physics.** The flow regime is set by KC and Re. Near KC 10 the wake sweeps
back over the cylinder, which amplifies drag. DNV-RP-C205 models this with ψ,
and with C_M falling from 2.0 as KC rises. The API and ISO storm values are
single numbers for high KC, and the API commentary adjustment for KC is not held
by this module. As a result, for a rough member:

| KC | 3 | 6 | 9 | 11 | 20 | 30 |
|---|---:|---:|---:|---:|---:|---:|
| DNV Cd (rough) | 0.594 | 0.909 | 1.224 | 1.434 | 1.05 × ψ | 1.05 × ψ |
| DNV Cm (rough) | 2.000 | 1.868 | 1.736 | 1.648 | 1.252 | 1.200 |

Table: DNV coefficients by KC against API and ISO Cd 1.05 and Cm 1.2 (rough).

- Below KC ≈ 7.3, DNV drag is lower and DNV inertia is higher than API.
- Between KC ≈ 7.3 and 12, both DNV coefficients are higher than API.
- At large KC the coefficients meet. With ψ = 1.0 as an input and D = 0.5 m
  (KC 28.9), Cd and Cm are 1.05 and 1.2 in every row.

Roughness acts through C_DS (0.65 smooth, 1.05 rough). It applies in all three
codes, so it causes spread only through the coefficient rules above.

The coefficients assume post-critical flow. The runner reports Re, and below
Re = 1e6 it adds a note that the coefficients are used outside their range
(DNV-RP-C205 Sec. 6.7.1.5, p. 56). A sub-critical Cd is **not established**.

**Convention.**

- F_k accounts for directional spreading and irregularity that a 2D regular
  wave omits. DNV applies 1.0 to a long-crested design wave. API and ISO allow
  0.85 to 1.0 by storm type. F_k scales both velocity and acceleration, so drag
  changes as F_k² on the wave part.
- b reduces the current inside a jacket. It scales the current and not the wave.
  The register holds no DNV-RP-C205 blockage rule, so the DNV row applies none.
  Whether DNV-RP-C205 requires blockage is **not established**.
- With F_k = 1.0 and an isolated member (b = 1), the only differences left are
  Cd and Cm. A test checks this.

At high KC with ψ = 1.0, the D = 0.5 m case gives a ratio of 1.248 between
DNV and API. All of it comes from convention: the largest differing step is b,
then F_k. With F_k = 1.0 and b = 1.0 the ratio is 1.000.

## Gaps

- Every wave-register clause is `to verify`. Only the C_DS values and the
  Re > 1e6 range are confirmed (DNV-RP-C205 October 2010, Sec. 6.7.1.5, p. 56).
  Pages for the other clauses are not recorded.
- For KC ≥ 12, DNV ψ comes from a figure that the module does not hold. The
  DNV row needs `psi_high_kc` as an input and reports that it is an input.
  Without it the row reports that it cannot run. At KC = 12 the formula gives
  ψ = C_π (1.466 rough), so an input of 1.0 just above KC 12 leaves a
  discontinuity in Cd. The true figure value is **not established**.
- The KC adjustment of Cd and Cm in the API commentary is not held. The ISO
  edition is not recorded. NORSOK N-003 has no function.
- Wave theory, Doppler shift and current profile are held common here. Their
  effect is in `wave_loads.codes.spread_by_step` and the [wave README](README.md).
- The HTML is an example only. Its print pagination has not been checked.
