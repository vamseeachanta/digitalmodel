# Berthing energy lookup tables (P14 module 11)

**Answer.** Five tables, **119,305 cells**, built from the PIANC WG33 (2002) deterministic method as `digitalmodel` implements it. **No cell breaks an invariant**: energy scales exactly with v² and with displacement, and every factor stays in its published range. 1,573,654 cell and neighbour-pair checks were run under 99 declared invariants. Probes outside the published ranges found **two input-check gaps**, each opened as an issue and **since fixed on main**. Both energy functions now refuse all 10 probes (`range_probes()`, `summary.json`):

- **#6288, fixed by #6501.** `hydrodynamics.berthing_energy.berthing_energy` and `tug.fendering.berthing_energy` accepted Ce, Cs or Cc above 1 and Cm below 1, and returned an energy. Ce = 1.2 gave 360 kNm where Ce = 0.5 gives 150 kNm.
- **#6289, fixed by #6510.** `tug.fendering.berthing_energy` read `True` as 1 (1 t, or 1 m/s).

The Deckhand tool `berthing_energy` matches the table at all 24 nodes checked. 14 energies are equal to the last bit, the other 10 differ by at most 3.51e-16 (relative), and all 24 verdicts agree. The seven worked cases H1 to H7 agree with hand calculations.

Screening result. Verify with a qualified engineer before use.

## Tables

| Table | Cells | Function called per cell | Axes (values after refinement) |
|---|---:|---|---|
| `energy` | 59,850 | `hydrodynamics.berthing_energy.berthing_energy` and `tug.fendering.berthing_energy` | displacement 1,000–1,000,000 t (19), velocity 0.02–0.9 m/s (15), Ce 0.3–1.0 (7), Cm 1.1–2.0 (5), Cs 0.9, 1.0, Cc 0.8, 0.9, 1.0 |
| `pianc2002` | 59,136 | `hydrodynamics.fender_design.energy_by_method(..., "pianc2002")` | displacement 10,000 and 100,000 t, velocity 0.1 and 0.3 m/s, block coefficient 0.40–0.95 (12), first contact x/LBP 0–0.5 (14), berthing angle 0–20° (8), keel clearance/draught 0.02–1.5 (11) |
| `velocity` | 204 | `fender_design.brolsma_velocity`, conditions a–e as columns | ship size 1,000–500,000 t (204): DWT under PIANC 2002 (Trelleborg) or displacement under BS 6349-4 (ShibataFenderTeam) |
| `cc` | 104 | `fender_design.berth_configuration_factor`, 12 columns (3 structures × 2 bases × 2 added-mass methods) | KC/D 0–2 (13), angle 0–89° (8) |
| `cs` | 11 | `fender_design.softness_factor`, 2 bases | fender deflection 0.01–3 m (11) |

- **Ship proportions.** The `pianc2002` table fixes L/B = 6.5 and B/T = 2.5. These are assumed values, typical of full hull forms. LBP, beam and draught then follow from the displacement and Cb (M = ρ Cb L B T, ρ = 1.025 t/m³), so Ce depends only on Cb, x/LBP and the angle.
- **Velocity.** The `pianc2002` table takes the caller's velocity. The Brolsma velocity is in the `velocity` table.
- **Other fixed inputs.** The ship type is bulk, which sets only the abnormal factor (1.75, smallest ships). The structure is open, and the same ship is also run against a solid quay in `energy_closed_knm`. The fender deflection is 1 m.
- **Contact position.** The first contact is in the forward half (x/LBP 0 to 0.5) because the angle is positive (bow nearer the berth). The module refuses an aft contact at a positive angle. The aft half at a negative angle is the mirror image.
- **Refinement.** Midpoints are added where the pass flag flips or log10 E jumps by more than 0.25 (`energy`), where Ce changes by more than 0.02, Cm by more than 0.05 or a module advisory flag flips (`pianc2002`), and where a velocity changes by more than 0.005 m/s (`velocity`).
  - `energy` and `pianc2002` reached their 60,000-cell cap after one pass.
  - The `cc` and `cs` tables are step functions. They are not refined. Instead their axes carry each edge value and the value one part in 1e9 beside it: KC/D 0.10, 0.15 and 0.50, 5°, and 0.15 m.
  - The refined Cb axis is 0.40, 0.45 (and 1e-9 below), 0.55, 0.65, 0.72, 0.80, 0.85, 0.90, 0.90000000045, 0.9000000009 and 0.95. The Cb flag now flips between 0.90 and 0.9000000009, so the midpoint lies there.
- **Pass flag.** The `energy` table's pass flag is against a fixed fender of 1,000 kNm (`RATED_ENERGY_KNM`). The energies do not depend on it.

## Invariants

All 99 declared invariants hold on every cell or neighbouring pair:

- **`energy`.**
  - E ∝ v² and E ∝ M, for both functions.
  - E ∝ Ce, Cm, Cs and Cc.
  - The Deckhand function's energy × Cc equals E. Its verdict equals the table's verdict at Cc = 1.
  - No NaN.
- **`pianc2002`.**
  - E ∝ v² and E ∝ M.
  - Ce is in (0, 1]. Cm is in [1.5, 1.8]. Cs and Cc are in [0.9, 1.0], for the open berth and the solid quay.
  - Cm does not rise with KC/D.
  - Ce rises as the contact moves toward its peak and falls past it (see below).
  - Cc = 1.0 with the keel-clearance Cm, so the solid-quay energy equals the open-berth energy.
  - Design energy = normal energy × abnormal factor.
  - The ship's Cb equals the axis Cb.
  - Ce equals the manuals' geometric form to 1e-9 (an independent formula).
  - 0.5 M v² × `factor_product` equals the normal energy, and `factor_product` is finite.
  - The Cb advisory flag (`cb_flagged`) is raised exactly where the requested Cb is outside 0.45–0.90.
  - The module's own flag (`cb_flag_module`, stored as 1.0 or 0.0, not as a bool, so that a lookup does not treat it as a flag edge) differs from it only where the rebuilt Cb, M / (ρ L B T), crosses a range edge by roundoff. This happens at all 4,928 cells with Cb 0.90 (2 × 2 × 14 × 8 × 11). There the rebuilt Cb is 0.9000000000000006 at 10,000 t and 0.9000000000000008 at 100,000 t. The table's flag treats a relative gap up to 1e-12 (`CB_ROUNDOFF`) as roundoff. The edge probes 1e-9 outside the range are still flagged.
  - No NaN.
- **`velocity`.** Each condition's velocity does not rise with ship size, a < b < c < d < e at every size, every value is within 0.017–0.865 m/s (the table's own extremes), and no NaN.
- **`cc`.** Every column is within 0.9–1.0 (PIANC basis) or 0.8–1.0 (SFT basis), and does not fall as KC/D or the angle rises. Cc = 1.0 for an open berth, with the keel-clearance Cm, and above 5°. `cc_semi_closed_pianc2002_ueda` is 1.0 at 5° or less by **assumption**. The module labels this choice `CC_PARTLY_CLOSED_ASSUMED`, with the note that PIANC 2002 (4.2.7) gives no partly closed value. PIANC 2002 was not read for this table, so that note is the module's statement, not a checked one. Under the SFT basis the same berth takes 0.9 at KC/D ≤ 0.5 (for example KC/D 0.3, 2.5°). The column is listed in `ASSUMED_COLUMNS` and in the table's `meta["assumed"]`.
- **`cs`.** Cs is within 0.9–1.0 and does not fall as the deflection rises. Cs = 1.0 under the PIANC basis.

**Ce and the contact position.** A first version of the check required Ce never to fall as the contact moved toward midships. It failed at 528 neighbour pairs, all at 20° between x/LBP 0.45 and 0.5. That is the physics, not the module. Ce = 1 where the velocity passes through both the contact and the centre of mass, at xg = (B/2) tan α. At 20° with L/B = 6.5 that point is x/LBP = 0.472, so Ce falls between 0.472 and 0.5. The check now in use follows the peak.

**Ce in practice.** The typical Ce range in the Trelleborg manual is 0.3–1.0. 7,172 of the 59,136 `pianc2002` cells have Ce below 0.3, down to 0.139. (The first build counted 7,216. Its Cb midpoint at 0.875 held 264 such cells, and the new midpoint at 0.90000000045 holds 220.) All of them have the contact within 0.15 LBP of the bow. This is information, not a break: the formula and its inputs are inside their ranges. At quarter-point contact (Cb 0.72–0.85, 0–10°) the table gives Ce 0.517–0.619; the manual gives about 0.4–0.6. At third-point contact the table gives 0.706–0.788; the manual gives about 0.6–0.8.

## Hand calculations

The module value is in `summary.json` (`hand_cells`). Every cell except H3 is a table node.

| Cell | Inputs | Hand calculation | Hand | Module |
|---|---|---|---:|---:|
| H1 | M 50,000 t, v 0.15 m/s, Ce 0.5, Cm 1.65, Cs 0.9, Cc 1 | 0.5 × 50,000 × 0.0225 = 562.5; × 1.65 × 0.5 × 0.9 | 417.65625 kNm | 417.65625 |
| H2 | M 200,000 t, v 0.10 m/s, Ce 0.7, Cm 1.8, Cs 1.0, Cc 0.9 | 0.5 × 200,000 × 0.01 = 1,000; × 0.7 × 1.8 × 0.9. Fails a 1,000 kNm fender | 1,134.0 kNm | 1,134.0 |
| H3 | ShibataFenderTeam (2026) p. 19 example: 125,000 t, LBP 236 m, B 43 m, T 15.1 m, x = LBP/3, 5° | Cb = 125,000 / (1.025 × 236 × 43 × 15.1) = 0.7959; K = (0.19 × 0.7959 + 0.11) × 236 = 61.65 m; R = √(39.33² + 21.5²) = 44.83 m; R cos φ = 39.33 sin 5° + 21.5 cos 5° = 24.85 m; Ce = (61.65² + 24.85²)/(61.65² + 44.83²) | 0.761 (manual) | 0.76039 |
| H4 | M 100,000 t, v 0.10 m/s, Cb 0.80, x/LBP 0.25, 0°, KC/D 0.30 | L = (100,000 × 6.5² × 2.5 / (1.025 × 0.80))^(1/3) = 234.414 m; K/L = 0.19 × 0.8 + 0.11 = 0.262; (B/2L)² = (1/13)² = 0.0059172; (xg/L)² = 0.0625; Ce = (0.068644 + 0.0059172)/(0.068644 + 0.0625 + 0.0059172) = 0.543999; Cm = 1.875 − 0.75 × 0.30 = 1.65; E = 0.5 × 100,000 × 0.01 × 0.543999 × 1.65 = 448.799 kNm; × 1.75 | Ce 0.543999, Cm 1.65, E 448.799 kNm, design 785.399 kNm | 0.5439992, 1.65, 448.7993, 785.3988 |
| H5 | Brolsma a at 75,000 t; b at 10,000 t | a: log-log between Trelleborg's p. 23 values at 50,000 t (0.052) and 100,000 t (0.039): 0.052 × 0.75^(ln 1.5 / ln 2) = 0.052 × 0.845114 = 0.0439460; b: printed value | 0.0439460 m/s; 0.192 m/s | 0.0439460; 0.192 |
| H6 | Cc, solid quay, Ueda Cm, 2.5° | SFT basis, KC/D 0.3 (≤ 0.5): 0.8. PIANC basis, KC/D 0.1 (< 0.15): 0.9. PIANC basis, KC/D 0.3: 1.0 | 0.8; 0.9; 1.0 | 0.8; 0.9; 1.0 |
| H7 | Cs, Trelleborg basis (option `tfadm-2024`, p. 27) | Deflection 0.15 m (≤ 150 mm): 0.9. Just above 0.15 m: 1.0 | 0.9; 1.0 | 0.9; 1.0 |

H3 is a module call, not a table node, because the example ship has L/B 5.49. The manual prints 0.761 after rounding K to 61.7 m. With that K the same formula gives 0.76067, which also rounds to 0.761.

16 Brolsma values were compared: every value printed by both manuals on the rows 1,000, 10,000, 100,000 and 500,000 t. They equal the module's table (largest difference 2.8e-17 m/s). This is a sample of the numeric entries the two manuals share, not all of them. Trelleborg keys the rows by DWT, ShibataFenderTeam by displacement, and the comparison matches numbers only. At 500,000 t, condition a, Trelleborg prints 0.017 m/s. ShibataFenderTeam prints an asterisk there and discourages speeds below 0.08 m/s. The table's lower extreme, 0.017 m/s, therefore rests on Trelleborg alone.

## Deckhand tool

The tool `berthing_energy` (server aceengineer 1.0.0; checked at commit c6f946f, and the live service at commit 43b5889 returned the same values) is a JavaScript port of `tug.fendering.berthing_energy`. It has no Cc input.

- **How it was checked.** The tool was run at 24 nodes of the `energy` table with Cc = 1: 20 drawn with seed 192, the two nodes nearest the pass/fail edge, and the smallest and largest energies. It ran as the local stdio server of that commit, with a fender of 1,000 kJ. One case was also called on the live service, and it matched the local server exactly.
- **Result.** All 24 energies match the table: 14 to the last bit, the rest within 3.51e-16 (relative; the largest is 3.509e-16). All 24 verdicts match. The tool warned that 1,000,000 t is above its ordinary range of 700,000 t. These are normal energy comparisons for one fender of 1,000 kJ, at Cc 1, without the abnormal factor or WG211 factors. They do not establish that a design is adequate.
- **Where the values are.** The tool outputs are in `tests/lookup/data/berthing_deckhand_cells.json`.
- **The tool is stricter than the module.** Its input schema limits Ce and Cs to (0, 1] and Cm to [1, 5]. It also refuses booleans, so #6288 and #6289 reached only Python callers before main fixed them.

## How to read the table

- **Build.** `python scripts/lookup/build_berthing_table.py` writes the tables (CSV, Parquet, meta JSON) and their violation lists to `reports/lookup/berthing/` (git-ignored), and `summary.json` here.
- **Look up.** `berthing.lookup_energy(table, outputs, **point)` checks the surrounding cells first. For trusted points between nodes, it calls the underlying method for `pianc2002` and `velocity`. It also calls the energy equation when velocity lies between nodes or the request includes `log10_energy`. This preserves the hull geometry, the log-log velocity curve and the quadratic dependence on speed.
  - **Accepted input.** Each point value must be a finite real number: `int`, `float`, or a NumPy integer or float scalar, also as a 0-d array. Booleans, wrapped or not (`True`, `np.bool_`, `np.array(True)`), raise `ValueError`. Masked arrays (masked or not, including `np.ma.masked`), arrays of one or more elements, complex numbers, NumPy timedeltas and datetimes (scalars or 0-d arrays, in any unit), strings and `None` raise `TypeError`. NaN, infinity, an integer too large for a float, negative values, and zero where the input must be positive raise `ValueError`. Zero is allowed only for the berthing angle and contact position (`pianc2002`) and the `cc` table's KC/D and angle. The cell functions and grid values follow the same rules. `ship_dimensions` requires positive displacement and proportions, with 0 < Cb ≤ 1. Direct cells require angles from 0° up to but excluding 90° and a contact in the forward half (0 ≤ x/LBP ≤ 0.5). Zero or non-finite dimensions, energies and utilisation raise `ValueError` before a verdict is returned.
  - A custom grid can span both Cb advisory limits with both endpoints flagged. If their flag disagrees with the requested Cb, the lookup is untrusted.
  - A missing input raises `KeyError` naming it. A point key that the table does not sweep (for example `rated_energy_knm`, `structure` or a misspelt name) raises `ValueError`; it is never dropped. Call the cell function for such an input.
  - Its result has `trusted = False` outside the grid or across a flag edge. In the step tables (`cc`, `cs`) it is also untrusted when the cell's corners differ in a requested output (`"step in <output>"` in `flag_boundary`). Example: Cs at 0.150000000075 m, between the probes 0.15 and 0.15000000015 m. Interpolation would give 0.95, where the direct value is 1.0. Then call the cell function directly (`energy_cell`, `pianc_cell`, `cc_cell`, `cs_cell`). Where the corners agree, their value is returned exactly.
  - A non-finite interpolated value raises `ValueError`.
- **Lookup comparison.** With seed 192 and 400 points per output, the returned values match direct calls at all 317 trusted energy points and all 400 points for each PIANC output tested. Both paths use the same method between nodes. The zero differences in `summary.json` measure agreement only. The table below records the earlier errors from multilinear interpolation alone at the same points.

  | Table, output | Trusted points | Relative error: median | p99 | max |
  |---|---:|---:|---:|---:|
  | `energy`, E | 317 | 1.04 % | 5.3 % | 5.3 % |
  | `pianc2002`, `factor_product` | 400 | 0.20 % | 1.15 % | 1.4 % |
  | `pianc2002`, Ce | 400 | 0.22 % | 1.08 % | 1.3 % |

  All 400 `pianc2002` points are trusted. In the first build, 14 and 18 of them fell in the band between Cb 0.85 and 0.90, where the module's roundoff flag flipped. Main now treats any bool output as a lookup flag (#6527), so `cb_flag_module` is stored as a number; as a bool it would make 30 and 46 of these points untrusted again.

  For example, at 0.2 m/s halfway between 0.1 and 0.3 m/s, linear interpolation of energy uses a mean squared speed of 0.05 m²/s². The actual squared speed is 0.04 m²/s². That difference overstates energy by 25%. Use `lookup_energy` or the direct cell function for intermediate points.
- **Ranges and refusals.** `range_probes()` lists what each energy function does with an out-of-range factor or a boolean; today both refuse all 10 probes. `KNOWN_CAUSES` records the issue that each gap was filed under, and `FIXED_BY` the pull request that fixed it. A test compares the published `summary.json` probes with the live ones.

## Sources

The status column records the original manual comparisons. The independent recalculation used the published [fender design guide, revision 7](../../reports/modules/fender_design/fender-design-generic.md), sections 3 and 4, for the energy equation, geometry, factor rules and selected velocity knots. The bulk abnormal factor of 1.75 is the smallest-ship assumption from PIANC WG33 (2002), Table 4.2.5, as reported in that guide. The publisher PDFs were unavailable for this check. Independent confirmation of the manual page references, the attribution of each velocity knot and the exact wording of the boundary rules is not established.

| Value | Source 1 | Source 2 | Status |
|---|---|---|---|
| E = 0.5 M v² Ce Cm Cs Cc | Trelleborg Fender Application Design Manual MN-FEN-V4.0-EN (2024) p. 28 | ShibataFenderTeam Design Manual (2026) p. 22 | confirmed |
| K = (0.19 Cb + 0.11) LBP; Ce = (K² + R² cos² φ)/(K² + R²) ≤ 1 | Trelleborg p. 25 | ShibataFenderTeam p. 19 | confirmed |
| Cm 1.8 at KC/D ≤ 0.1, 1.875 − 0.75 KC/D between, 1.5 at ≥ 0.5 | Trelleborg p. 24 | ShibataFenderTeam p. 18 | confirmed |
| Cs 0.9 at deflection ≤ 0.15 m, 1.0 above | Trelleborg p. 27 | ShibataFenderTeam p. 20 (bounds only) | Trelleborg gives the exact step. SFT prints upper bounds, and both of its inequalities include 0.15 m, so SFT does not settle the value at exactly 0.15 m. The step at 0.15 m rests on Trelleborg alone. |
| Cc 0.9 for a solid quay under parallel approach (Trelleborg: angle < 5°, KC < 15 % of draught; SFT: angle ≤ 5°, 0.8 or 0.9 by KC/D); 1.0 for an open berth or above 5°; 1.0 with the keel-clearance Cm | Trelleborg p. 27 | ShibataFenderTeam p. 20 | confirmed. The two manuals differ at exactly 5°, and the module follows SFT (≤ 5°). |
| Cc for a partly closed berth, Ueda Cm, ≤ 5°: 1.0 (PIANC basis) | — | — | **assumed** (module `CC_PARTLY_CLOSED_ASSUMED`). The module notes that PIANC 2002 gives no value; PIANC 2002 was not read, so this is not checked. The SFT basis is a different basis, 0.9 at KC/D ≤ 0.5 (SFT p. 20). |
| Brolsma velocities, conditions a–e | Trelleborg p. 23 (by DWT) | ShibataFenderTeam p. 21 (by displacement) | equal on the 16 values compared, a sample of the shared entries. DWT and displacement are different measures, and the caller chooses. 25 of the module's printed knots are Trelleborg's alone: condition a at 20,000 t and above (including 0.017 m/s at 500,000 t and the 50,000 and 100,000 t values used in H5), b from 200,000 t, c at 400,000 and 500,000 t, and every condition at 2,000 and 4,000 t. SFT prints an asterisk at most of them. 15 knots are SFT's alone: the 15,000, 75,000, 150,000 and 250,000 t rows. The counts are taken from the module's table; which manual prints which knot is the second reader's reading of the two manuals' pages. |
| Ce typically 0.4–0.7 for side berthing; in practice 0.3–1.0 | ShibataFenderTeam p. 19 | Trelleborg p. 25 | shown for information only. The sources do not use this as a limit. |
| Typical Cb: container 0.6–0.8, general cargo and bulk 0.72–0.85, tankers 0.85, ro-ro 0.7–0.8 | Trelleborg p. 24 | ShibataFenderTeam p. 8 (PIANC 2002 column) | confirmed |
| Cb plausibility range 0.45–0.90 (module flag) | module constant | — | **assumed**: the module itself marks it ASSUMED |
| Ship proportions L/B 6.5, B/T 2.5 | — | — | **assumed** (table inputs) |

This table covers the WG33 (2002) method as implemented. PIANC WG33 itself was unavailable for this review. WG211 (2024) uses a semi-probabilistic method. Formal supersession of WG33 is not established here because the publisher notice was unavailable.
