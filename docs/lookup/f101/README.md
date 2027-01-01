# DNV-RP-F101 Part A as a lookup table (pilot c143)

**Answer.** The invariant check finds 7,412 cells on main where the Part A allowable pressure of
`dnv_f101_psf` breaks a physical expectation. The refined table has 19,908 cells, and the base
grid gives 228 of 1,500. Every violating cell lies at or beyond the factored-depth limit
gamma_d (d/t)* >= 1, which is d/t >= 0.70159 for these factors. Below that limit no cell
violates an invariant. In 3,764 of the cells no applicability flag is raised. The worst cell
returns 206.5 times the intact pressure of the same pipe. The same check on the head of #5749
(71acab32) finds 0 violations in 9,272 cells. #5749 fixes the whole region.

The table does not make the calculation faster. One lookup takes 22.3 µs and one direct call
9.8 µs. The table is useful for two other reasons:

* the spread band shows how much the result moves between neighbouring inputs;
* the invariant sweep found the defect region without anyone guessing the inputs.

## What the pilot builds

* `src/digitalmodel/lookup/`: `sweep`, adaptive refinement, `lookup`, `spread`, `check` and
  `save` (CSV always, Parquet when `pyarrow` imports). Uses the standard library only.
* `src/digitalmodel/lookup/f101.py`: the worked table. Each cell calls
  `digitalmodel.asset_integrity.dnv_rp_f101.dnv_f101_psf` and repeats no formula.
  `dnv_rp_f101.py` and `circumferential_defect.py` are unchanged.
* `scripts/lookup/build_f101_table.py`: builds the full table and writes `summary.json` and the
  chart in this folder. It also writes the table and the full violation list to
  `reports/lookup/f101/`, which git ignores.
* `tests/lookup/`: generic behaviour on functions with known answers, and the F101 small grid
  (230 cells, under 1 s).

## Grid and fixed inputs

| Item | Value |
|---|---|
| d/t | 0 to 0.95 in 20 equal steps, plus 6 boundary probes (below) |
| L / sqrt(D t) | 0.1 to 20, 15 values log spaced |
| D/t | 15, 30, 45, 60 |
| D | 24 in, held; t = D / (D/t) |
| Steel | API 5L X65, f_u = SMTS 77,600 psi (`SMTS_PSI`) |
| Factors | 2010 tables, normal safety class, relative sizing, StD[d/t] = 0.08 |
| gamma_m, gamma_d, epsilon_d | 0.74, 1.27904, 1.00312 (from `gamma_m_factor`, `gamma_d_factor`, `epsilon_d_fractile`) |
| Refinement | midpoint where neighbouring p/p_intact differ by more than 0.05 or a flag flips; cap 20,000 cells |

Table 1: Sweep definition. The refined table has 79 x 63 x 4 = 19,908 cells after 3 passes.
Refinement stopped at the cap, because the singularity at gamma_d (d/t)* = Q keeps asking for
more points.

The boundary probes are d/t values where the code changes behaviour for these factors. Three
probes sit at gamma_d (d/t)* = 1: d/t = 0.7015867772829623 and one binary step either side.
One sits at the d/t = 0.85 validity flag. One sits at (d/t)* = 0.999, where the code clips the
adjusted depth: d/t = 0.9187504. One puts (d/t)* one binary step below 1, the roundoff case:
d/t = 0.9197503999999999. That last probe was checked for all four D/t values:
(d/t)* = 0x1.fffffffffffffp-1.

## Invariants

1. **Not above intact.** `p_allow <= 2 t f_u / (D - t)` of the same pipe.
2. **Non-increasing in d/t.** Checked along every grid line.
3. **Non-increasing in L.** Checked along every grid line.
4. **Zero or a flag at and beyond the depth limit.** The limit is the factored depth
   gamma_d (d/t)* within 1e-12 of 1 or above it. There the factored formula has no remaining
   ligament. Here `p_allow` must not exceed 1e-9 p_intact, or the result must carry an
   applicability flag.
5. **No NaN** in the allowable or intact pressure.

The comparison tolerance is relative 1e-9.

## Findings on main (c84889b0, 22 Dec 2026)

| Invariant | Base grid (1,500) | Refined grid (19,908) | d/t range | L/sqrt(Dt) range | Flagged cells | Max p_allow / p_intact |
|---|---|---|---|---|---|---|
| not above intact | 64 | 2,684 | 0.7076 to 0.95 | 0.121 to 1.414 | 1,232 of 2,684 | 206.5 |
| zero or flag beyond depth limit | 72 | 3,572 | 0.7076 to 0.85 | 0.1 to 1.116 | 0 of 3,572 | 206.5 |
| non-increasing in d/t (pairs) | 32 | 208 | 0.70159 to 0.9164 | 0.1 to 1.414 | 36 of 416 | 206.5 |
| non-increasing in L (pairs) | 168 | 7,036 | 0.7076 to 0.95 | 0.1 to 1.414 | 7,120 of 14,072 | 206.5 |
| no NaN | 0 | 0 | | | | |

Table 2: Invariant violations of `dnv_f101_psf` on main. Every violating cell has
gamma_d (d/t)* >= 1. All four D/t values are affected in the same way, because p/p_intact
depends only on d/t and L/sqrt(Dt). Distinct violating cells: 7,412 refined and 228 base.
Below the limit: 0.

The mechanism is the one #5749 describes. Beyond gamma_d (d/t)* = 1 the numerator
1 - gamma_d (d/t)* is negative:

* where Q > gamma_d (d/t)*, the code clamps the result to 0;
* at Q = gamma_d (d/t)*, the denominator is zero and the pressure goes to infinity;
* where Q < gamma_d (d/t)*, both terms are negative and the code returns a positive pressure.

Short defects therefore get a positive pressure. A defect with Q just below gamma_d (d/t)*
gets an arbitrarily high one. Between d/t 0.70159 and 0.85 none of these results is flagged.
Above (d/t)* = 0.999 the clip holds the pressure constant in d/t: the d/t 0.9197504 and 0.95
rows in Table 4 are equal.

### Counterexamples from the second review of #5749

| Case | p_allow, psi | p_intact, psi | (d/t)* | gamma_d (d/t)* | Flag | Invariants broken |
|---|---|---|---|---|---|---|
| Old `DEEP` fixture (D 812.8 mm, t 19.1 mm, d 0.80 t, L 60 mm, f_u 495.26 MPa, StD 0.075, gamma_m 0.85, gamma_d 1.275, epsilon_d 1.0) | 4,380.47 | 3,457.17 | 0.875 | 1.115625 | none | not above intact; zero or flag |
| Round 2 (D 20, t 0.5, d 0.4, L 0.2 in, f_u 70,000 psi, StD 0.10, gamma_m 0.85, gamma_d 1.0, epsilon_d 2.0) | 1,884.90 | 3,589.74 | 1.0 | 1.0 | none | zero or flag |
| Same, epsilon_d chosen so that (d/t)* is one binary step below 1 | 1,884.90 | 3,589.74 | 0x1.fffffffffffffp-1 | 0.9999999999999999 | none | zero or flag |

Table 3: Review counterexamples run through the same invariants on main
(`f101.review_cases()`). On #5749 head 71acab32 all three return 0 psi with an applicability
flag and break no invariant. Units: 25.4 mm/in and 145.0377377 psi/MPa.

## Known violations listed by the tests

`tests/lookup/data/f101_known_violations_main.json` holds the 48 violations (38 distinct cells)
of the test grid. The grid is d/t {0, 0.3, 0.6, 0.7, 0.7015867772829624, 0.75, 0.8, 0.85, 0.9,
0.9197503999999999, 0.95} by L/sqrt(Dt) {0.1, 0.3, 1, 3, 20} by D/t {15, 60}, without
refinement. Each row below holds for both D/t values.

| d/t | L/sqrt(Dt) | gamma_d (d/t)* | Q | p_allow / p_intact at D/t 15, psi | at D/t 60, psi | Flag | Broken |
|---|---|---|---|---|---|---|---|
| 0.7015867772829624 | 0.1 | 1.0000 | 1.0015 | 0 / 11,086 | 0 / 2,631 | no | D (start of pair) |
| 0.7015867772829624 | 0.3 | 1.0000 | 1.0139 | 0 / 11,086 | 0 / 2,631 | no | D (start of pair) |
| 0.75 | 0.1 | 1.0619 | 1.0015 | 8,427 / 11,086 | 2,000 / 2,631 | no | Z D L |
| 0.75 | 0.3 | 1.0619 | 1.0139 | 10,714 / 11,086 | 2,542 / 2,631 | no | Z D L |
| 0.8 | 0.1 | 1.1259 | 1.0015 | 8,318 / 11,086 | 1,974 / 2,631 | no | Z L |
| 0.8 | 0.3 | 1.1259 | 1.0139 | 9,346 / 11,086 | 2,218 / 2,631 | no | Z L |
| 0.8 | 1 | 1.1259 | 1.1446 | 0 / 11,086 | 0 / 2,631 | no | D (start of pair) |
| 0.85 | 0.1 | 1.1898 | 1.0015 | 8,284 / 11,086 | 1,966 / 2,631 | no | Z L |
| 0.85 | 0.3 | 1.1898 | 1.0139 | 8,972 / 11,086 | 2,129 / 2,631 | no | Z L |
| 0.85 | 1 | 1.1898 | 1.1446 | 39,367 / 11,086 | 9,341 / 2,631 | no | A Z D L |
| 0.9 | 0.1 | 1.2538 | 1.0015 | 8,267 / 11,086 | 1,962 / 2,631 | yes | L |
| 0.9 | 0.3 | 1.2538 | 1.0139 | 8,797 / 11,086 | 2,088 / 2,631 | yes | L |
| 0.9 | 1 | 1.2538 | 1.1446 | 21,815 / 11,086 | 5,176 / 2,631 | yes | A L |
| 0.9197503999999999 | 0.1 | 1.2790 | 1.0015 | 8,262 / 11,086 | 1,961 / 2,631 | yes | L |
| 0.9197503999999999 | 0.3 | 1.2790 | 1.0139 | 8,754 / 11,086 | 2,077 / 2,631 | yes | L |
| 0.9197503999999999 | 1 | 1.2790 | 1.1446 | 19,578 / 11,086 | 4,646 / 2,631 | yes | A L |
| 0.95 | 0.1 | 1.3177 | 1.0015 | 8,262 / 11,086 | 1,961 / 2,631 | yes | L |
| 0.95 | 0.3 | 1.3177 | 1.0139 | 8,754 / 11,086 | 2,077 / 2,631 | yes | L |
| 0.95 | 1 | 1.3177 | 1.1446 | 19,578 / 11,086 | 4,646 / 2,631 | yes | A L |

Table 4: Known violations on main in the test grid, which #5749 fixes.
A = above intact; Z = non-zero and unflagged beyond the depth limit; D = increase with d/t;
L = increase with L. "Start of pair" marks the zero cell before an increase. The flag is
`DNV_F101_DT_GT_0.85`.

The tests make these checks:

* `test_no_new_invariant_violation` fails on any violation outside the list.
* `test_factored_depth_guard_leaves_no_invariant_violation` requires no violation at all,
  now that #5749 is on main, and pins the allowable pressure at d/t 0.8, L/sqrt(Dt) 0.3,
  D/t 15 to 0 (factored depth 1.12587). The list is kept as the record of the
  pre-#5749 region.

## Footprint and advantage

| Quantity | Value |
|---|---|
| Base grid | 1,500 cells, 0.021 s |
| Refined grid | 19,908 cells (19,908 calls), 3 passes, capped, 0.48 s |
| CSV | 3,458,007 bytes (15 columns) |
| Parquet | 240,994 bytes |
| Meta JSON | 3,355 bytes |
| One lookup (multilinear, pure Python) | 22.3 µs |
| One direct `dnv_f101_psf` call | 9.8 µs |
| Interpolation error below the limit, p/p_intact (1,463 random points away from flags) | median 0.00024, 99th percentile 0.0038, max 0.034 |
| Violations found on main | 7,412 cells (refined), 228 (base) |
| Violations found on #5749 head 71acab32 | 0 of 9,272 cells (refinement not capped) |
| Test grid | 230 cells, F101 tests under 1 s |

Table 5: Footprint, measured with CPython 3.12.3 on a 4-core cloud container on 22 Dec 2026.
`summary.json` holds the full record. The timings are from a single run.

The table costs memory and disk; the direct call does not. For a closed-form function like
this one the lookup is 2.3 times slower than the call. The advantage is in what the table
shows:

* **Variation.** `spread` gives the range over the neighbouring cells beside the single value.
  At d/t 0.45, L/sqrt(Dt) 1 the band on the test grid spans the 9 % interpolation error of that
  coarse grid.
* **Coverage.** The invariant sweep tested 19,908 input combinations in 0.5 s. It located
  every cell of the region #5749 fixes, including the two boundary-roundoff probes.
* **Trust signal.** `lookup` reports `outside_grid` and `flag_boundary`, so a reader knows when
  an interpolated value straddles a change of regime.

A lookup speed-up is not established for any function in this repo. It would need a
calculation whose direct call costs more than about 25 µs, for example an iterative solver.

## Chart

![Allowable pressure against d/t for three defect lengths, with the spread band](f101_pressure_vs_depth.png)

Figure 1: Allowable pressure from the lookup table against d/t on main for X65, D/t 30, normal
class, StD 0.08, at L/sqrt(Dt) = 0.297, 1.02 and 4.40. Bands are the minimum and maximum over
the neighbouring d/t and L cells, with D/t held. The dashed line is the intact pressure
2 t f_u/(D - t) = 5,352 psi. Right of gamma_d (d/t)* = 1 (shaded) the short defect rises above
the intact pressure, and the 1.02 curve has its singularity at Q = gamma_d (d/t)*. PNG,
91,642 bytes.

## Not established

* Physical validation. The invariants are internal consistency checks on the code. They are
  not a comparison with burst tests.
* Other grades, other safety classes and other StD values. The pilot sweeps one steel and one
  factor set, as specified. Other StD values move the limit d/t = 1/gamma_d - epsilon_d StD.
* Lookup error near the limit. Interpolation error is measured only away from flags. Across
  `beyond_depth_limit`, `lookup` reports `flag_boundary` and the value is not used.

## Reproduce

```bash
python scripts/lookup/build_f101_table.py            # full table, summary.json, chart
python -m pytest tests/lookup -q                     # small grid, generic behaviour
```

To check another code version, run the same script with that version's `src` first on
`PYTHONPATH`. That is how the #5749 head was checked.
