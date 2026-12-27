# Pipeline thermal expansion lookup table (P14 module 15)

**Answer.** The table has **379,316 cells** in three tables. They cover the fully restrained effective axial force, the anchor length and the free-end expansion of a long line with soil friction, as `digitalmodel.subsea.pipeline.global_buckling` and `thermal_expansion` compute them. **No cell breaks an invariant**: 10,017,390 cell and neighbour-pair checks under 62 declared invariants. More temperature or pressure never lowers the force, anchor length or end expansion, and more friction or weight never raises the anchor length or end expansion. The input checks from #6397 resolve #6352, #6353 and #6354. The current solver rejects 12 invalid probes. For the remaining probe it infers the omitted bore area. At 10 MPa the pressure term adds 0.268048 MN to 1.863047 MN, giving 2.131096 MN.

**Deckhand tool `thermal_growth`.** It ports `free_thermal_expansion`. At 24 nodes it was asked for the free growth of the node's anchor length, and all 24 answers equal the table's `free_growth_anchor_m` to the last bit. At the 16 nodes with no pressure, half the tool's answer equals the table's end expansion within 1.7e-16 (relative). One case was also checked through the chat connector, with the same result.

**Hand checks.** H1 to H8 agree with the hand calculations below to better than 1e-8 (relative). All are table nodes.

**Elastic flag.** It checks von Mises stress at both wall surfaces, with the signed effective force: **147,132 of the 299,376 main cells** and **16,558 of the 20,000 lay cells** are elastic.

The underlying pipeline solvers are unchanged by this lookup.

## What each cell calls

| Output | Module call |
|---|---|
| `thermal_force_mn` | `PipeSection.from_dimensions(...).fully_restrained_thermal_force(dT)`, E A_s α ΔT |
| `restrained_force_mn` (S_fr) | `effective_driving_force(pipe, temperature_rise_K, internal_pressure_pa, internal_area_m2 = π/4 d², poisson_ratio = 0.3, residual_lay_tension_N)`, E A_s α ΔT + Δp A_i (1 − 2ν) − H, compression positive, clipped at 0 |
| `friction_n_m` | `friction_force_per_length(W, μ_a)`, μ_a W |
| `anchor_length_m` | `anchor_length(S_fr, f_a)`, S_fr / f_a from a free end with no end tension |
| `end_expansion_m` | half of `feed_in_per_buckle(S_fr, 0, f_a, E, A_s)`. The module's feed-in balance is two sides of S_fr² / (2 f_a E A_s), and a free end is one side. The module has no end-expansion function of its own. |
| `free_growth_anchor_m` | `free_thermal_expansion(L_a, α, ΔT)`, the function the Deckhand tool ports |

The table code adds only unit conversion, the wall t = D / (D/t), the bore d = D − 2t, and the elastic-limit flag.

**Elastic-limit flag `elastic`.** The module has no yield check, and steel grade enters only through this flag. The longitudinal wall stress is σ_L = (Δp A_i − S_signed) / A_s, where S_signed = E A_s α ΔT + Δp A_i (1 − 2ν) − H is the effective force before the clip at zero (`effective_force_signed_mn`). The clip suits the compression-only buckling outputs (force, anchor length, end expansion), but a lay tension above the thermal and pressure terms still puts the wall in tension. The Lamé stresses for internal pressure are checked at both surfaces. At the outer surface the hoop stress is σ_h = 2 Δp A_i / A_s and the radial stress 0 (`von_mises_outer_mpa`). At the bore the hoop stress is Δp (D² + d²) / (D² − d²) and the radial stress −Δp (`von_mises_bore_mpa`, √(½[(σ_h − σ_r)² + (σ_r − σ_L)² + (σ_L − σ_h)²])). `von_mises_mpa` is the larger of the two, and the flag is True when it is not above SMYS. Where it is False, the linear-elastic model is outside its range. The table has no plasticity model, so force, expansion and stress there are not valid results. It is a validity flag, not a design-code check. 147,132 of the 299,376 main cells and 16,558 of the 20,000 lay cells are elastic. Checking only the outer surface with the clipped force passed 11,088 more main cells and 1,834 more lay cells (413 lay cells from the clip and 1,421 from the bore).

## How to read the table

| Table | Cells | Axes | Use |
|---|---:|---|---|
| `main` | 299,376 | ΔT 0–200 K (11 values), Δp 0–50 MPa (9), OD 0.1143–1.219 m (4), D/t 10–60 (7), SMYS 245–555 MPa (12; base nodes API 5L B, X42, X52, X60, X65, X70, X80), μ_a 0.1–1.0 (3), W 100–10,000 N/m (3) | Every input in one sweep, for the invariants and the elastic flag |
| `scaled` | 59,940 | ΔT (37), Δp (36), D/t (45) | Values: the D²- and friction-free columns, densely refined |
| `lay` | 20,000 | ΔT (50), Δp (16), residual lay tension H 0–20 MN (25), for OD 0.508 m, D/t 20, X65, μ_a 0.5, W 2,000 N/m | The clip of S_fr at zero once H exceeds the thermal and pressure terms (6,236 clipped cells) |

- **Build.** `python scripts/lookup/build_thermal_expansion_table.py` takes about a minute. It writes the tables (CSV, optional Parquet and meta JSON) to `reports/lookup/thermal_expansion/` (git-ignored) and `docs/lookup/thermal_expansion/summary.json`. `scripts/lookup/capture_thermal_deckhand.py` re-captures the Deckhand cells.
- **Refinement.** Midpoints are added where `elastic` (or `in_compression`) flips, or where neighbouring cells differ by more than the tolerance: 0.1 in `von_mises_ratio` for `main`; 0.25 MN/m² in S_fr / D², 500 N/m² in end expansion × f_a / D² and 1 MPa in von Mises stress for `scaled`; 0.25 MN in S_fr for `lay`. Each table reached its cap (300,000, 60,000 and 20,000 cells) after 1, 3 and 4 passes. In `main` the refinement went to ΔT, Δp, D/t and SMYS, the axes the flag depends on.
- **Scale-free columns: use these for values.** L_a f_a = S_fr, and end expansion × f_a = S_fr² / (2 E A_s), so neither depends on friction or weight. At fixed D/t, both scale exactly with D², and the table checks that at every node. So:
  - S_fr (MN) = `restrained_force_per_od2_mn_m2` (MN/m²) × D² (m²);
  - L_a (m) = 1e6 × S_fr (MN) / (μ_a × W (N/m)). For H1: 1e6 × 13.4304204 / (0.3 × 1,000) = 44,768.068 m;
  - end expansion (m) = `end_expansion_x_fa_per_od2_n_m2` (N/m²) × D² (m²) / (μ_a × W (N/m)).
  Over 400 random points in `scaled` (seed 1515), interpolation error for S_fr / D² is 0.019 % median and 0.111 % at most. For the end-expansion column it is 0.071 % median. Its largest relative error is 5.930 % at ΔT 1.544 K, Δp 4.565 MPa, D/t 23.41 (56.227 against 53.079 N/m², 3.148 N/m² absolute), where the value is small. Its largest absolute error, 105.32 N/m², is at ΔT 177.54 K, Δp 10.537 MPa, D/t 16.55, only 0.124 % relative. For the governing von Mises stress the error is 0.009 % median and 0.686 % at most (0.289 MPa).
- **Do not interpolate the raw columns across `main`.** The OD, friction and weight axes have 3 or 4 nodes, and the outputs are power laws in them. Over 400 random points, the raw S_fr has a 10.9 % median error (287 trusted points) and the raw end expansion 207 % (274 trusted points). Use the scale-free columns, or call `thermal_cell` directly.
- **Lookup.** `thermal_expansion.lookup_thermal(table, outputs, **point)` refuses NaN, infinite and boolean inputs, missing axes, unknown inputs, and unknown, repeated or empty output lists. Its result has `trusted = False` outside the grid or across a flag edge; call `thermal_cell`, `scaled_cell` or `lay_cell` directly there. A trusted interpolation can still have `elastic = False`. Check the flag before using the result. The scaled table has no grade axis, so compare the stress with the actual SMYS and call `thermal_cell` near yield.
- **Long line only.** End expansion and anchor length assume a fully restrained middle section. A line shorter than 2 L_a is short (`is_short_line`), and the profiles from its two ends meet before full restraint. Line length is not an axis.

## Hand checks

Main-table node: ΔT = 100 K, OD 0.6096 m, D/t 20, X65, μ_a 0.3, W 1,000 N/m. Then t = 0.03048 m, d = 0.54864 m, A_s = π t (D − t) = π × 0.03048 × 0.57912 ≈ 0.0554541 m², and A_i = π/4 × 0.54864² ≈ 0.236409 m². Operands shown with ≈ or fewer digits are rounded; the hand values use full precision.

| | Quantity | Hand | Table |
|---|---|---:|---:|
| H1 | E A_s α ΔT = 207e9 × 0.0554541 × 1.17e-5 × 100 | 13.4304204 MN | 13.4304204 MN |
| H2 | with Δp = 20 MPa: + 20 × 0.236409 × (1 − 0.6) ≈ 1.8912755 MN | 15.3216959 MN | 15.3216959 MN |
| H3 | L_a = 1e6 × 13.4304204 / (0.3 × 1,000) | 44,768.0679 m | 44,768.0679 m |
| H4 | end expansion = α ΔT L_a / 2 = 1.17e-5 × 100 × 44,768.0679 / 2 | 26.1893197 m | 26.1893197 m |
| H5 | Δp = 20 MPa: A_i / A_s = 0.81 / 0.19, σ_h = 2 × 20 × 0.81 / 0.19 | 170.526316 MPa | 170.526316 MPa |
| H5 | σ_L = (20 × 0.236409 − 15.3216959) / 0.0554541 (MN, m²) | −191.032105 MPa | −191.032105 MPa |
| H5 | outer von Mises = √(170.526² + 170.526 × 191.032 + 191.032²) | 313.286595 MPa | 313.286595 MPa |
| H5 | bore hoop = 20 × (1 + 0.81) / (1 − 0.81) | 190.526316 MPa | 190.526316 MPa |
| H5 | bore von Mises = √(½[(190.526 + 20)² + (−20 + 191.032)² + (−191.032 − 190.526)²]) = √(½ × 219,159.7); 331.03 / 450 = 0.736, elastic | 331.028805 MPa | 331.028805 MPa |

Lay-table nodes: OD 0.508 m, D/t 20, so A_s = π × 0.0254 × 0.4826 ≈ 0.0385098 m² and A_i = π/4 × 0.4572² ≈ 0.164173 m².

| | Quantity | Hand | Table |
|---|---|---:|---:|
| H6 | ΔT 10 K, H 5 MN: E A_s α ΔT = 0.932668 MN < 5 MN, so S_fr is clipped | 0 (L_a 0, end 0) | 0 |
| H7 | ΔT 100 K, Δp 25 MPa, H 5 MN, all in MN: 9.32668 + 25 × 0.164173 × 0.4 − 5 | 5.96841304 MN | 5.96841304 MN |
| H7 | L_a = 1e6 × 5.96841304 / (0.5 × 2,000) | 5,968.41304 m | 5,968.41304 m |
| H7 | end expansion = S_fr² / (2 f_a E A_s) = (5.96841304e6 N)² / (2 × 1,000 × 207e9 × 0.0385098) | 2.23432577 m | 2.23432577 m |
| H8 | ΔT 0, Δp 0, H 20 MN: S_fr clipped to 0, but S_signed = −20 MN, so σ_L = 20 / 0.0385098 > 450 MPa, not elastic | 519.348748 MPa | 519.348748 MPa |

## Sources

- **SMYS by grade.** The values come from `digitalmodel.materials.grades`: B 245, X42 290, X52 360, X60 415, X65 450, X70 485 and X80 555 MPa. They were confirmed in two supplier publications. One is the Octal Steel "API 5L PSL2 pipe mechanical properties" table, which prints those minima with the psi values. The other is the thyssenkrupp Steel "Steel for line pipes" catalogue, whose grade names L245 to L555 carry the same MPa numbers. SSAB's X70 page also gives 70.3 ksi (485 MPa). The registry cites API 5L, 46th edition, §9.3.2 Table 7 for PSL2. Direct verification against API 5L is not established.
- **Material constants, assumed.** E = 207 GPa, ν = 0.3 and α = 1.17e-5 per K, the module default for α, are typical C-Mn steel values. A standards basis for these assumed properties is not established. EngineersEdge cites 1.17e-5 per °C from ASME B31.8, but that is a secondary page. For thermal loading only (Δp = 0 and H = 0), S_fr ∝ E α and end expansion ∝ E α². With pressure or lay tension these do not hold, because the pressure and lay terms do not depend on E or α: at ΔT 0, Δp 20 MPa, OD 0.6096 m, D/t 20 the force is 1.891 MN for any E and α, and the end expansion halves when E doubles.
- **Force and displacement.** `buckling_common.py` cites DNV-RP-F110 (October 2007), §5.3.1 Eq. 7, with compression negative. Direct verification against the standard is not established. Independently, zero axial strain gives σ_L = 2ν Δp A_i / A_s − E α ΔT before residual tension. Subtracting the wall force and H from pressure thrust gives the signed compression used here. Integrating (S_fr − f_a x)/(E A_s) from zero to S_fr/f_a gives the one-end displacement. Free growth follows [OpenStax, University Physics Vol. 2, §1.3](https://openstax.org/books/university-physics-volume-2/pages/1-3-thermal-expansion).
- **Stress.** With A = Δp A_i / A_s the Lamé stresses are A ± B, where B = A at the outside and B = A + Δp at the bore. The [MOOSE deviatoric stress calculation](https://github.com/idaholab/moose/blob/83b82a4f0841978d4947bf8c9e6f35cc34fbba24/modules/solid_mechanics/include/utils/RankTwoScalarTools.h) reduces to σ_VM² = (σ_L − A)² + 3B². For the elastic case in [ANSYS VM38, 2023 R2](https://github.com/ansys/pymapdl/blob/5f22932565ccff70015696bf75b712891796f1e5/src/ansys/mapdl/core/examples/verif/vm38.dat), radii 4 and 8 in and internal pressure 12,990 psi give A = 4,330 psi and B = 277,120/r² psi with r in inches. At the two element centres r = 4.4 and 7.6 in the hoop stresses are 18,644 and 9,128 psi, within 0.01% of the published targets.

## Checks

- **Lookup tests.** `tests/lookup/test_thermal_expansion_lookup.py` covers the worked cases, grid and output validation, exact lay balance, extreme stresses, solver probes and planted invariant breaks.
- **CI** is the check of record.

Screening result. Verify with a qualified engineer before use.
