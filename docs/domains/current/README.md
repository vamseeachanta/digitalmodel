# Current loads on unit members (#5003, current phase)

The [one-metre CSV](current-1m-verification.csv) gives **759.569 to 2,152.500 N**.
At equal profile and surface condition, the three sets of coefficients held in
the register give the same force. The profile and the roughness explain the range.
The [depth lookup](current-unit-member-lookup.csv) gives local drag and column
totals for other speeds and depths.

## Force on one metre

The comparison follows the [wind check on 1 m²](../wind/verification-lookup.md)
(#4974). Take a vertical cylinder of diameter 1 m, from 24 to 25 m below still
water in 100 m of water. The steady surface speed is 2 m/s and the density is
1,025 kg/m³. Current acts normal to the cylinder. These are trial inputs.
The interval keeps all four profiles within the registered DNV Reynolds range.
Even at the lower end under linear shear, `Re = 1.5 × 1 / 1.19e-6 = 1.26e6`,
above the Sec. 6.7.1.5 limit of 1e6 using the viscosity at 15 °C.

The slab force at unit Cd is `0.5 × 1025 × 2² × 1 × 1 = 2050 N`.
For each row, `force_N = 2050 × K`, where `K = profile_factor × Cd`.
The profile factor is the mean of the **squared** speed ratio over the metre.
The force integrates the varying drag over that length.

### Hand checks

Let `x = (100 − s)/100`, where `s` is depth in metres. The end values are
`a = 0.76` and `b = 0.75`. For a power law `V/Vs = x^α`, integration gives
`P = (a^p − b^p) / (0.01 p)`, with `p = 1 + 2α`. The 1/5 exponent is a
trial choice. Each code uses the same four profiles to isolate the Cd step.

| Profile | Hand calculation for P | P | Smooth, Cd 0.65 (N) | Rough, Cd 1.05 (N) |
|---|---|---:|---:|---:|
| Slab | 1² | 1.00000000 | 1332.500 | 2152.500 |
| Power law, 1/5 | (500/7)(a^(7/5) − b^(7/5)) | 0.89367173 | 1190.818 | 1923.628 |
| Power law, 1/7 | (700/9)(a^(9/7) − b^(9/7)) | 0.92284136 | 1229.686 | 1986.416 |
| Linear shear to zero at bed | (a² + ab + b²)/3 | 0.57003333 | 759.569 | 1226.997 |

Table 1. Mean square speed ratio P and force on the metre. Each force uses
the unrounded P. For example, linear shear on a smooth cylinder gives
`2050 × 0.65 × (0.76² + 0.76 × 0.75 + 0.75²)/3 = 759.569 N`.

### Which step changes the force?

- **Code** — `code_max_min` divides the highest force by the lowest at fixed
  profile and surface. The ratio is 1.000 for DNV, API RP 2A-WSD and ISO 19902.
  The API and ISO coefficients still need verification. The comparison covers
  register values only and excludes API RP 2SK.
- **Profile** — at fixed Cd, slab gives 1.7543 times the linear shear force
  (75.43% higher). Compared with slab, the 1/5 and 1/7 forces are 10.63% and
  7.72% lower respectively.
- **Roughness** — at fixed profile, rough gives `1.05/0.65 = 1.6154` times
  smooth (61.54% higher). Together the two steps make the rough slab force
  2.8338 times the smooth linear shear force, a difference of 1,392.931 N.

The CSV column `cd_basis` names the register key. The `cd_status` column
applies to the coefficient alone. Site applicability, averaging period,
load factors and dynamic amplification are not established for this check.
Regenerate the table from the repository root with
`python -m digitalmodel.current_loads.lookup --verification docs/domains/current/current-1m-verification.csv`.
The hand checks are in `tests/current_loads/test_current_loads.py`.

## Calculation basis and scope

Steady current drag on a vertical circular member, current normal to the
member, speeds non-negative and in one direction.

- Drag per metre: `f(s) = 0.5 rho Cd D V(s)^2`.
- Force over a depth range: `F = 0.5 rho Cd D ∫ V^2 ds`.
- Moment about the seabed: `M = 0.5 rho Cd D ∫ (d - s) V^2 ds`.

`s` is depth below still water level and `d` is water depth. The module also
reports the moment about the member's lower end and the depth of the line of action.

The profile functions in `profiles.py` cover the following cases.

| Profile | Speed `V(s)` | Integration |
|---|---|---|
| Power law (1/7th by default) | `Vs ((d - s)/d)^alpha` | closed form |
| Slab | `Vs` over the full depth | exact (Simpson on a linear segment) |
| Linear shear | `Vs` to `Vb` over a shear depth, `Vb` below | exact |
| DNV wind-generated | linear shear, `Vb = 0` at `d0 = 50 m` | exact |
| Tabulated (measured) | linear between measured points, 0 to `d` | exact |
| Sum of components | e.g. tidal + wind-generated | Gauss-Legendre |

Table 2. Profile definitions and integration methods.

## Code basis

The [register](../../../src/digitalmodel/current_loads/data/current_basis_register.yml) lists each code value
with its document, edition and clause. The source documents were not
retrievable when the register was built, so every entry was `clause_status: to verify`.
Under #5198 the steady-flow drag entries of DNV-RP-C205 (2010) Sec. 6.7.1.5, p. 56
(smooth, rough, transition, and the Re > 1e6 range) are `confirmed`. The source is
the repository's wind register (`cylinder.dnv.cds`), which records a read of the
public October 2010 copy. The check in #5705 also confirmed the tidal and
wind profiles in Sec. 4.1.4 and the viscosity at 15 °C in App. F, Table F-1.
The design density and the API and ISO entries remain `to verify`.
A value and its clause shall be read against the project edition before design use.

| Code | Profile rule | Cd, circular member | Clause |
|---|---|---|---|
| DNV-RP-C205 (2010) | tidal: 1/7 power law; wind-generated: linear to zero at `d0 = 50 m`; total = sum of components | steady flow `C_DS(Δ)`: 0.65 for `Δ < 1e-4`, `(29 + 4 log10 Δ)/20` between, 1.05 for `Δ > 1e-2`; `Δ = k/D` | Sec. 4.1.4 (profile, confirmed); Sec. 6.7.1.5, p. 56 (`C_DS`, confirmed, Re > 1e6); Table 6-1, p. 56 (roughness, marine growth to verify) |
| API RP 2A-WSD (21st ed.) | site-specific profile, stretched to the wave surface; no default shape | 0.65 smooth, 1.05 rough | Sec. 2.3.1b (profile), 2.3.1b(7) (Cd) |
| ISO 19901-1 / ISO 19902 | 19901-1: site-specific profile from data; coefficients in 19902 | 0.65 smooth, 1.05 rough | 19901-1:2015 cl. 9.3 and 9.4 and Annex A (to verify); 19902 cl. 9.5.2 |
| API RP 2SK (3rd ed.) | site-specific speed and profile | not established | Sec. 3.5 (to verify) |

Table 3. Profile and drag bases held for a circular member. ISO 19901-1 supplies
the profile basis and ISO 19902 supplies Cd. The register associates the API
RP 2A-WSD smooth value with wave plus current. Its use here is a sensitivity
check. The ISO 19902 edition and the API RP 2SK member Cd are not established.

## Full-column reference case

Vertical cylinder D = 1 m, surface current 1.0 m/s, water depth 100 m, member
from the surface to the seabed, rho = 1025 kg/m³. For this comparison the
analyst selects a slab for API RP 2A-WSD and a 1/7 power law for ISO.

| Code | Profile | Surface | Cd | f at surface (N/m) | Total force (kN) | Moment about seabed (kN m) | Lever above seabed (m) | Clause status |
|---|---|---|---|---|---|---|---|---|
| DNV-RP-C205 | power_1_7 | smooth | 0.65 | 333.1 | 25.91 | 1457.4 | 56.25 | confirmed |
| DNV-RP-C205 | power_1_7 | rough | 1.05 | 538.1 | 41.85 | 2354.3 | 56.25 | confirmed |
| DNV-RP-C205 | dnv_wind_linear_d0 | smooth | 0.65 | 333.1 | 5.55 | 485.8 | 87.50 | confirmed (component only) |
| DNV-RP-C205 | dnv_wind_linear_d0 | rough | 1.05 | 538.1 | 8.97 | 784.8 | 87.50 | confirmed (component only) |
| API RP 2A-WSD | slab | smooth | 0.65 | 333.1 | 33.31 | 1665.6 | 50.00 | to verify |
| API RP 2A-WSD | slab | rough | 1.05 | 538.1 | 53.81 | 2690.6 | 50.00 | to verify |
| ISO 19902 | power_1_7 | smooth | 0.65 | 333.1 | 25.91 | 1457.4 | 56.25 | to verify |
| ISO 19902 | power_1_7 | rough | 1.05 | 538.1 | 41.85 | 2354.3 | 56.25 | to verify |
| API RP 2SK | slab | not established | not established | not established | not established | not established | not established | not established |

Table 4. Status covers the profile and Cd. Verify the density for all loads. Full-column results from `codes.spread_table_markdown(codes.reference_spread())`.
Only an explicit `cd_2sk` input produces a numerical API RP 2SK example.
The default spread excludes its missing load.

The full-column case is below the Reynolds range of DNV-RP-C205 Sec. 6.7.1.5: `Re = V D / nu = 1.0 × 1.0 / 1.19e-6 = 8.4e5`, and the clause states its `C_DS` for `Re > 1e6`. `reference_spread()` therefore warns with `PostCriticalReynoldsWarning`. The DNV-RP-C205 rows apply the post-critical coefficients outside that range. The register confirms the 1.19e-6 m²/s viscosity at 15 °C.

The full-column hand checks use surface drag
`f₀ = 0.5 × 1025 × 0.65 × 1 × 1² = 333.125 N/m`.

- For the slab, `F = f₀ d = 33 312.5 N` and `M = F d/2 = 1 665 625 N m`.
- For the 1/7 power law, `∫ (h/d)^(2/7) dh = 7d/9`, so `F = 25 909.7 N` and the lever is `9d/16 = 56.25 m`.
- For DNV wind-generated current, `F = f₀ d0/3 = 5 552.1 N` and `M = f₀ (d d0/3 - d0²/12) = 485 807 N m`.

### Spread and its cause

The spread covers the total-current rows. The wind-generated rows describe one
component, not a total, so they are excluded.

| Step | Force ratio | Moment ratio |
|---|---|---|
| Profile: slab / 1/7 power law, same Cd | 9/7 = 1.286 | 8/7 = 1.143 |
| Cd: rough / smooth (1.05 / 0.65), same profile | 1.615 | 1.615 |
| Overall max / min | 2.077 | 1.846 |

Table 5. Spread by step for the full-column case (`codes.spread_by_step`).

At equal profile, the three sets of held coefficients give the same Cd (0.65 smooth, 1.05 rough). The
spread comes from the marine-growth state and from the profile the analyst
chooses where the code requires site data. It does not come from a disagreement
between codes. The 2SK coefficient is not held, so this finding does not yet cover 2SK.

### Static and dynamic

This phase covers mean (static) drag only. Current is treated as steady. Peak
loads, vortex-induced vibration and the OrcaFlex check of mean, peak and
dynamic amplification are not established. They need the wave phase
(combined kinematics and profile stretching) and an OrcaFlex model of the
unit member.

## Depth lookup table

`current-unit-member-lookup.csv` contains 504 rows and is regenerated by
`python -m digitalmodel.current_loads.lookup <out.csv>`. A test checks that the
committed file matches the generator.

- Rows: profile (`slab`, `power_1_7`, `linear_shear` to zero at the seabed,
  `dnv_wind_linear_d0`) × water depth (50, 100, 200 m) × depth below surface
  (0 to the water depth) × surface speed (0.25 to 2.0 m/s).
- Columns: speed and drag per metre at the row depth; force on a member from
  the surface to the row depth and its moment about the seabed; total force and
  moment for the full water column.
- Basis: D = 1 m, **Cd = 1.0**, rho = 1025 kg/m³. For another member,
  multiply forces and moments by `Cd × D`. For another surface speed with the
  same profile shape, scale by `(V/Vs)²`.

Limits of use:

- vertical, fully submerged member with current normal to it; for an inclined
  member, use the normal velocity component;
- steady drag only, with no waves, profile stretching, current blockage,
  shielding, VIV drag amplification or dynamic response;
- the Cd values are post-critical Reynolds-number values. The full-column case
  has `Re = V D / nu ≈ 8.4e5` (nu = 1.19e-6 m²/s), near the drag-crisis range
  of a smooth cylinder. The applicable Cd at this Re is not established in
  this module, and the Re dependence in DNV-RP-C205 Sec. 6 shall be checked;
- the table checks the order of magnitude of a design answer. It does not
  replace a site-specific profile.

The issue's "checked against a worked job" criterion is not yet met. Only the
hand calculations in the tests check the table.

See [combined environmental loads](../environmental-loads/combined-loads.md) for unit flow profiles and the seven wind-wave-current combinations.
