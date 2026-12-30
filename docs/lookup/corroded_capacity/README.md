# Corroded pipe remaining strength: lookup table (pilot P14, module 27)

**Screening result. Verify with a qualified engineer before use.** Treat a through-wall defect as a leak. The positive Part B values at d = t are diagnostics for #6035 and give no basis for continued operation.

**Answer.** There are two tables with 636,726 cells in total. The full table (596,736 cells) sweeps four module functions. The dense ratio table (39,990 cells) is the one to interpolate in. Of the 30 cell rules and 48 rules for neighbouring cells, only one fails. DNV Part B returns a positive pressure at d = t, where a through-wall defect requires zero or a refusal.

| Function | Cells at d = t | Positive at d = t | Fraction of intact | Issue |
|---|---|---|---|---|
| `corroded_pipe.b31g_original` | 10,656 | 0 | 0 | #6406, fixed on main by #6571 |
| `corroded_pipe.modified_b31g` | 10,656 | 0 | 0 | #6406, fixed on main by #6571 |
| `dnv_rp_f101.dnv_f101_single_defect` (Part B) | 10,656 | 10,656 | 0.0010 to 0.721 | #6035 (open; the table adds the 72 % short-defect case) |
| `dnv_rp_f101.dnv_f101_psf` (Part A), three classes | 10,656 | 0 | 0 | none |

Below d = t, nothing breaks in any cell:

- a deeper or longer defect never raises any pressure;
- a defect of zero depth gives the intact pressure exactly (B31G, Modified B31G, Part B);
- no pressure is above its intact pressure (Part A: γ_m × intact);
- a thinner wall never raises the pressure, and a higher grade never lowers it;
- Part A gives high ≤ normal ≤ low safety class;
- the validity flags are set above d/t 0.80 (B31G) and 0.85 (DNV), allowing a relative rounding tolerance of 1e-9.
- The ratio columns agree across D, D/t and grade to 1e-12.

Eight cells were hand-calculated (Table 3). The six partial-depth cells match to 10 significant figures; the two through-wall B31G cells are 0, as main's fix requires. The Deckhand `corrosion_capacity` tool ports Part B. It agrees with the module in all 43 captured cases: 123 values, largest relative difference 0. It refuses the 3 cases above d/t 0.85, where the module returns a flagged number. Twenty-two unusual inputs (NaN, infinity, zero, negative, booleans, d > t, L = 0, D/t 1.01) behave as expected in all four functions. NumPy int32, int64, float32 and float64 inputs give the same results as floats.

No module is changed.

## How to read the tables

- Run `python scripts/lookup/build_corroded_capacity_table.py` to reproduce the published build. It takes about 3 to 6 minutes, including 75 to 160 s for the full sweep, depending on the machine. It writes CSV and metadata to the git-ignored `reports/lookup/corroded_capacity/`. With PyArrow installed it also writes Parquet (12 MB for the full table, compared with 243 MB for CSV). `summary.json` here holds the counts, regions, hand cells, timing and errors.
- **For a value, use the ratio table**, then multiply by the method's intact pressure:
  - B31G: intact = 2 (1.1 SMYS) t / D;
  - Modified B31G: intact = 2 (SMYS + 10,000 psi) t / D;
  - DNV Part B: intact = 2 t SMTS / (D − t);
  - DNV Part A (normal class): `dnva_normal_ratio` × 2 t SMTS / (D − t). That product already includes γ_m.
  - The ratio columns are `b31g_rsf`, `mb31g_rsf`, `dnvb_rsf` and `dnva_normal_ratio`.
  - `lookup(ratio_table, {"d_t": .., "L_ratio": .., **corroded_capacity.RATIO_SLICE})`.
  - The study samples 2,000 points with d/t from 0 to 0.8 and excludes untrusted lookups and zero direct pressures from relative errors. The ratio comparison retains 1,987 points for each of B31G, Modified B31G and Part B, and 1,731 for Part A. Median relative errors range from 4e-7 to 9e-6. The first three methods have maxima of 1.41e-4, 2.21e-4 and 3.39e-4 respectively. Part A reaches 2.17 % near its depth limit.
- **The full table** holds pressures in psi for each grade. Each depth and length pair spans 12 wall ratios × 3 diameters × 8 grades = 288 cells. The pressure comparison retains 1,948 points for each of the first three methods and 1,699 for Part A. Interpolated pressures have a median error of 1.8 to 2.0 % and a worst error of 4.3 to 8.2 %. Read it at its nodes, or use it to see how the result changes between neighbouring inputs (`spread`).
- Use interpolated values only when `lookup` reports `trusted` and the method is applicable. Check the uniform flags even at a node. For a point outside the grid or across a flag boundary, choose a tabulated grade and call `corroded_capacity.cell(d_t, L_ratio, D_t, D_in, smys_psi)` directly. It accepts real numbers only (int, float, NumPy integer and floating scalars), with d/t in [0, 1], L/√Dt > 0, D/t > 1, D > 0 and `smys_psi` one of the eight tabulated grades. NaN, infinity, booleans (Python or NumPy), text, `Decimal`, arrays, complex numbers, NumPy `timedelta64` and `datetime64`, `None` and integers too large for a float raise ValueError. The physical dimensions and z must also be representable. Custom axes use the same numeric input checks. A D/t of 2 or less gives NaN and refusal flags in both DNV methods. Check `b31g_flagged`, `dnv_flagged`, `b31g_long` (z > 20), `mb31g_long` (z > 50), `dnva_limit_<class>` and `*_refused`.
- Interpolation between grades or across d = t raises a `grade` or `through_wall` boundary. At L/√(Dt) equal to √20 or √50 the corresponding B31G method takes the short branch. The conversion to inches adjusts L by a rounding step if necessary to preserve that choice.
- One lookup takes about 0.1 to 0.25 ms and one direct cell about 0.05 to 0.1 ms, depending on the machine. The table is for review and screening, not for speed.

### Axes

| Axis | Values |
|---|---|
| `d_t` (d/t) | 0 to 1 in steps of 0.05; probes at 0.80 (1 + 5e-9), 0.85 (1 + 5e-9), 0.999 (Part B clamp) and the Part A depth limits 0.678614 (high), 0.701587 (normal), 0.753084 (low). After refinement, 56 values in the full table and 215 in the ratio table. |
| `L_ratio` (L / sqrt(D t)) | 0.05, 0.1, 0.2, 0.3, 0.5, 0.7, 1, 1.5, 2, 3, 4, 5, 6, 8, 10, 15, 20, 30, 50; probes at sqrt(20) and sqrt(50), each × (1 ± 5e-9). After refinement, 37 values (full) and 186 (ratio). |
| `D_t` (D/t) | 5, 7.5, 10, 15, 20, 25, 30, 40, 50, 70, 100, 150 |
| `D_in` | 4.5, 24, 48 in |
| `smys_psi` | X42 to X80: 42,000, 46,000, 52,000, 56,000, 60,000, 65,000, 70,000, 80,000 psi. The DNV columns use SMTS 60,200, 63,100, 66,700, 71,100, 75,400, 77,600, 82,700, 90,600 psi. |

The ratio table is built on D/t 20, D 24 in and X65. The full table shows that any other slice gives the same ratios.

Fixed inputs:

- Part A: 2010 tables, relative depth sizing, StD[d/t] 0.08, so ε_d = 1.00312 and γ_d = 1.2 / 1.27904 / 1.31776 (low / normal / high). γ_m is 0.79 / 0.74 / 0.70.
- B31G safe pressure: P_f / 1.39, the module's default. It is not in the table; divide by 1.39.
- Part B allowable: 0.648 × capacity (F1 0.9 × F2 0.72). It is not in the table either.

Refinement adds a midpoint where a ratio column changes by more than 0.02 (full) or 0.002 (ratio table) between neighbours, or where a flag flips. Both tables stopped at their cell caps (600,000 and 40,000), after 2 and 4 passes.

### Not covered

- RSTRENG (`rstreng_effective_area`) takes a measured depth profile, not one depth and one length.
- Interacting defects, combined loads, the 2015 Part A tables (which the module marks as not checked), absolute sizing, and other StD values.
- Check flow stress against the specified tensile strength for the selected grade. For this X80 row, original B31G uses 1.1 × 80 = 88 ksi and Modified B31G uses 80 + 10 = 90 ksi. Both are below the tabulated 90.6 ksi. Applicability to a particular X80 pipe is not established by that comparison.
- Part B and Part A refuse D/t ≤ 2 (#6250), and `corroded_pipe` (B31G and Modified B31G) refuses D − 2t ≤ 0, so all four functions refuse the range probe at D/t 1.01. The table stays within D/t 5 to 150.

## Table 1: 78 invariants across cells and neighbours

For each of the six pressure columns (`b31g_pf_psi`, `mb31g_pf_psi`, `dnvb_cap_psi`, `dnva_{low,normal,high}_psi`):

- finite unless refused;
- not negative;
- not above intact (Part A: γ_m × intact);
- zero or refused at d = t;
- non-increasing in d/t and in L;
- non-increasing in D/t;
- non-decreasing in grade.

For B31G, Modified B31G and Part B: equal to intact at d = 0.

Part A at d = 0 is below γ_m × intact by design, because StD 0.08 adds ε_d StD = 0.0802 to the depth. With StD ≤ 0.04 it is exactly γ_m × intact, and a test checks this.

Also:

- the class order (high ≤ normal ≤ low);
- the flags against the d/t limits;
- each available ratio against its pressure divided by the intact pressure (relative tolerance 1e-12)
- for each ratio column, independence of D, D/t and grade (in both directions, rel 1e-12).

| Invariant broken | Base grid (178,848 cells) | Full table (596,736) | Ratio table (39,990) |
|---|---|---|---|
| through-wall: `b31g_pf_psi` | 0 | 0 | 0 |
| through-wall: `mb31g_pf_psi` | 0 | 0 | 0 |
| through-wall: `dnvb_cap_psi` | 6,624 | 10,656 | 186 |
| any other of the 78 | 0 | 0 | 0 |
| distinct cells | 6,624 | 10,656 | 186 |

Before main's #6571, B31G broke in 3,456 / 7,776 / 121 cells and Modified B31G in 6,624 / 10,944 / 188 (the grids then had 590,976 and 39,856 cells). The tests no longer accept a B31G break at d = t.

## Table 2: why the through-wall cells break

- **B31G and Modified B31G (#6406, fixed on main by #6571).** The defect area is idealised as 2/3 dL (B31G) or 0.85 dL (Modified B31G). At d = t this leaves A/A0 = 2/3 or 0.85, so the formula alone keeps a ligament that is not there (up to 0.998 and 0.996 of intact for short defects). Main now returns 0 whenever d ≥ t, so these columns no longer break.
- **Part B (#6035).** The formula gives 0 at d/t = 1, but `_capacity` clamps d/t at 0.999. With Q close to 1 the clamp leaves up to 72.1 % of intact: at L/sqrt(Dt) = 0.05, Q = 1.000387 and (1 − 0.999)/(1 − 0.999/Q) = 0.721.
- **Part A** returns 0 wherever γ_d (d/t)* ≥ 1, which includes every d = t cell.

## Table 3: hand calculations

These were done without the repository code, in inches and psi.

| # | Cell (d/t, L/√Dt, D/t, D, grade) | Method | Working | Hand | Table |
|---|---|---|---|---|---|
| H1 | 0.5, 1, 50, 24, X52 | B31G | S = 57,200; intact 2 S t/D = 2,288.0; z = 1, M = √1.8 = 1.341641; A/A0 = 1/3; P = 2,288 (2/3)/(1 − (1/3)/1.341641) | 2,029.5887 | 2,029.5887 |
| H2 | 0.6, 5, 40, 48, X60 | B31G, z = 25 > 20 | S = 66,000; intact 3,300.0; P = 3,300 (1 − 0.6) | 1,320.0 | 1,320.0 |
| H3 | 0.4, 3, 30, 24, X65 | Mod. B31G | S = 75,000; intact 5,000.0; z = 9, M = √(1 + 5.6475 − 0.273375) = 2.524703; A/A0 = 0.34; P = 5,000 (0.66)/(1 − 0.34/2.524703) | 3,813.5710 | 3,813.5710 |
| H4 | 0.7, 10, 15, 4.5, X42 | Mod. B31G, z = 100 > 50 | S = 52,000; intact 6,933.33; M = 0.032 × 100 + 3.3 = 6.5; A/A0 = 0.595; P = 6,933.33 (0.405)/(1 − 0.595/6.5) | 3,090.9399 | 3,090.9399 |
| H5 | 0.5, 2, 20, 24, X70 | DNV Part B | f_u = 82,700; t = 1.2; intact 2 t f_u/(D − t) = 8,705.263; Q = √(1 + 0.31 × 4) = 1.496663; P = 8,705.263 (0.5)/(1 − 0.5/1.496663) | 6,536.2341 | 6,536.2341 |
| H6 | 0.3, 2, 30, 24, X65 | DNV Part A, normal | γ_d = 1 + 4.6(0.08) − 13.9(0.08)² = 1.27904; ε_d = −1.33 + 37.5(0.08) − 104.2(0.08)² = 1.00312; (d/t)* = 0.38025; γ_d (d/t)* = 0.486354; intact 5,351.724; Q 1.496663; P = 0.74 × 5,351.724 (1 − 0.486354)/(1 − 0.486354/1.496663) | 3,013.4152 | 3,013.4152 |
| H7 | 1.0, 2, 50, 24, X65 | Mod. B31G, through-wall | d ≥ t, so P = 0 (#6571). The area formula alone: S = 75,000; intact 3,000; z = 4, M = √(1 + 2.51 − 0.054) = 1.859032; 3,000 (0.15)/(1 − 0.85/1.859032) = 829.0762 | 0 | 0 |
| H8 | 1.0, 2, 50, 24, X65 | B31G, through-wall | d ≥ t, so P = 0 (#6571). The area formula alone: S = 71,500; intact 2,860; M = √4.2 = 2.049390; 2,860 (1/3)/(1 − (2/3)/2.049390) = 1,412.9737 | 0 | 0 |

The Part B capacity at the H7/H8 cell is 9.525 psi (#6035), and Part A gives 0.

## Deckhand tool check

- `corrosion_capacity` ports `dnv_f101_single_defect` (the unfactored Part B capacity).
- The live service reported website commit `c6f946f9`. The 43 cases were captured from that commit's `mcp-server/local.js`. One live call matched the local server exactly: D 24, t 0.5, d 0.25, L 6 in, SMTS 77,600 psi gives 2,579.4159 psi.
- The cases are 36 grid cells (four grades × three geometries × three depth and length pairs) and seven probes: zero depth, d/t 0.85 exactly, 0.85 (1 + 5e-9), 0.9, d = t, L/√Dt 0.05 and 30.
- Capacity, intact pressure and Q agree in every accepted case, with a largest relative difference of 0. A NaN or infinite value on either side counts as a mismatch (difference infinity), so a capture holding NaN cannot pass.
- The tool accepts d/t = 0.85 and refuses the 3 cases above it. The module flags those 3 instead of refusing them; at d = t it returns 9.93 psi (#6035). This counts as agreement, because the tool is the stricter of the two.
- The captured cases are in `deckhand_capture.json`. `tests/lookup/test_corroded_capacity_lookup.py` re-checks them.

## Sources

The table records the original source checks. The independent numerical check used the [published predictions recorded in the benchmark](../../../benchmarks/asset_integrity/cases.yaml) and the [pipenostics 0.2.0 implementation](https://github.com/cran/pipenostics/tree/d28c6dadae542a413d36c1891872ea6e889f4fbe/R). The 24 predictions from Kiefner and Zelenak, Table 1, agree to the printed precision. The largest difference was 0.479 psi (37.521 versus 38 psi). The benchmark supports the 10 ksi addition for Modified B31G. The package uses a different flow stress for that method and excludes the Part B endpoint d/t = 0.85.

Independent confirmation against the original documents below is not established. The comparison checks the calculations, including the Part A factors against the repository’s 2010 examples, without verifying the source editions, grade specifications or regulatory applicability.

- [DNV-RP-F101 (October 2010)](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/RP-F101.pdf), DNV's own PDF;
- the April 1999 RP-F101 text in the former US Minerals Management Service report [TA&R 265AH](https://webarchive.library.unt.edu/web/20120921100106/http:/www.boemre.gov/tarprojects/265/265AH.pdf);
- [ORNL/TM-2019/1192](https://info.ornl.gov/sites/publications/Files/Pub126720.pdf) (Oak Ridge National Laboratory, 2019);
- Kiefner and Zelenak's report on PHMSA's research site ([Project 89, Section 8](https://primis.phmsa.dot.gov/rd/FileGet/323/Projno89_FinalRpt_11_Section_8_KiefnerRpt.pdf));
- [49 CFR 192.111](https://www.ecfr.gov/current/title-49/part-192/section-192.111).

| Value | Source 1 | Source 2 | Evidence |
|---|---|---|---|
| B31G: S = 1.1 SMYS, area 2/3 dL, M = √(1 + 0.8 z) for z ≤ 20, (1 − d/t) above | ORNL Sect. 2.1.1, 2.2.1, Eq. 6 and Table 3.1 | Kiefner, p. 5 | confirmed |
| Modified B31G: S = SMYS + 10,000 psi, 0.85 dL, M = √(1 + 0.6275 z − 0.003375 z²) for z ≤ 50, 0.032 z + 3.3 above | ORNL Eq. 10, 11, 15 and Table 3.1 | Kiefner, p. 5 | confirmed |
| DNV Part B: P = 2 t f_u/(D − t) (1 − d/t)/(1 − d/(tQ)), Q = √(1 + 0.31 (L/√Dt)²) | DNV 2010 Sec. 8.2 Step 1 | Kiefner, p. 6 ("DNV 2000") | confirmed |
| DNV: depth limit 85 % of t; grades up to X80; F1 = 0.9 | DNV 2010 Sec. 1.8 and 8.2 | TA&R 265AH Sec. 1 and 6.2 | confirmed |
| Part A γ_m 0.79 / 0.74 / 0.70 (relative sizing); γ_d polynomials for low, normal and high | DNV 2010 Tables 3-2, 3-7 and 3-8 | TA&R 265AH Tables 2.3 and 2.5 | confirmed |
| Part A ε_d = −1.33 + 37.5 a − 104.2 a² for 0.04 < a ≤ 0.16 (1.00312 at a = 0.08) | DNV 2010 Tables 3-7 and 3-8 | second source not readable (the 1999 table is an image) | **assumed** |
| B31G limit d ≤ 0.80 t | ORNL Sect. 2.1.1 | pipenostics 0.2.0, b31gpf (original B31G) | corroborated for original B31G |
| Safety factor 1.39 ≈ 1/0.72; class 1 design factor 0.72 | ORNL, PDF p. 41 (factor of safety 1.39) | 49 CFR 192.111 (class 1, F = 0.72) | confirmed |
| SMYS = grade number in ksi; PSL2 SMTS per grade | module grade matrix (`materials.grades`) | not re-checked here | **assumed** |

No unofficial copy of any standard was used. ASME B31G and API 5L themselves were not read: they are not free.
