# DNV-RP-F101 Part A as a lookup table (pilot c143)

**Decision.** At d/t = 0.3, L/sqrt(Dt) = 2 and D/t = 22.5 the allowable
pressure is 4,064.61 psi. The lookup uses the requested geometry between
nodes. A linear blend of the endpoint pressures gave 4,631.32 psi.

The sweep also checks the depth limit. Since #5749 all three review cases
return zero allowable pressure with an applicability flag. Tables 2 through
4 retain the results before that correction.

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
  (110 cells).

## Grid and fixed inputs

| Item | Value |
|---|---|
| d/t | 20 equally spaced values from 0 to 0.95 plus six probes, 25 distinct values |
| L / sqrt(D t) | 0.1 to 20, 15 values log spaced |
| D/t | 15, 30, 45, 60 |
| D | 24 in, held; t = D / (D/t) |
| Steel | API 5L X65, f_u = SMTS 77,600 psi (`SMTS_PSI`) |
| Factors | 2010 tables, normal safety class, relative sizing, StD[d/t] = 0.08 |
| gamma_m, gamma_d, epsilon_d | 0.74, 1.27904, 1.00312 (from `gamma_m_factor`, `gamma_d_factor`, `epsilon_d_fractile`) |
| Refinement | midpoint where neighbouring p/p_intact differ by more than 0.05 or a flag flips; cap 20,000 cells |

Table 1. The refined grid has 9,272 cells and no invariant violations.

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

## Historical findings before #5749 (c84889b0, 22 Dec 2026)

| Invariant | Base grid (1,500) | Refined grid (19,908) | d/t range | L/sqrt(Dt) range | Flagged cells | Max p_allow / p_intact |
|---|---|---|---|---|---|---|
| not above intact | 64 | 2,684 | 0.7076 to 0.95 | 0.121 to 1.414 | 1,232 of 2,684 | 206.5 |
| zero or flag beyond depth limit | 72 | 3,572 | 0.7076 to 0.85 | 0.1 to 1.116 | 0 of 3,572 | 206.5 |
| non-increasing in d/t (pairs) | 32 | 208 | 0.70159 to 0.9164 | 0.1 to 1.414 | 36 of 416 | 206.5 |
| non-increasing in L (pairs) | 168 | 7,036 | 0.7076 to 0.95 | 0.1 to 1.414 | 7,120 of 14,072 | 206.5 |
| no NaN | 0 | 0 | | | | |

Table 2: Invariant violations of `dnv_f101_psf` before #5749. Every violating cell has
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

Table 3: Review counterexamples run through the same invariants before #5749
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

Table 4. Historical violations in the test grid before #5749.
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
| Base grid | 1,500 cells |
| Refined grid | 9,272 cells, 6 passes, below cap |
| Test grid | 110 cells |

Table 5. Grid sizes. The build records timings, file sizes and invariant results
in `summary.json`.

Between nodes with uniform flags, `lookup` evaluates the pressure and capacity
ratio at the requested geometry. At d/t = 0.3, L/sqrt(Dt) = 2 and D/t = 22.5,
the allowable pressure is 4,064.61 psi. Linear interpolation in D/t overstated
the intact pressure. Use `spread` for the range over neighbouring cells and
check `outside_grid` and `flag_boundary` before using the point value.

## Chart

![Allowable pressure against d/t for three defect lengths, with the spread band](f101_pressure_vs_depth.png)

Figure 1. Allowable pressure for X65, D/t 30, normal class, StD 0.08.
The bands show the range over neighbouring d/t and L cells, holding D/t fixed.
The dashed line marks the intact pressure of 5,352 psi. The factored depth
reaches 1 at d/t ≈ 0.70159. Beyond that point the allowable pressure is zero.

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
