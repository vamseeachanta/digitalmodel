# Sling and lifting load lookup tables (P14 module 14)

**Answer.** Five tables, **84,733 cells**, built from the sling and lifting functions of `digitalmodel`. The checks ran 4,025,792 cell and neighbour-pair tests under 168 declared invariants. On current main, **every invariant holds on every cell, and every one of the 35 input probes behaves as expected**.

The first build of this table, on an older main, found four faults. Each was opened as an issue, and main has fixed and closed all four:

- **#6348, fixed by #6545.** `SlingConfig.calculate_sling_tension` rounded the tension to 0.1 kN, so it was not exactly proportional to the hook load. That gave 314,160 breaks (52,360 neighbour pairs along weight for each of 1 to 6 slings). The worst was 2.8 %, at 10 kN with 6 slings at 89° (1.8 kN returned, 1.7503 kN proportional). The tension is now unrounded, and the largest departure is 6.7e-16.
- **#6349, fixed by #6540.** `resultant_sling_load` (DNV 2.7-1 RSL) did not check the weight or the leg count: NaN, −100 and 2.5 legs returned values.
- **#6350, fixed by #6577.** The two-leg statics, `SlingConfig`, `lift_dynamic_factor` and `dnv_273_load_factors` read `True` as 1.
- **#6285, fixed by #6503.** `lifting_lug.code_checks` refused NumPy integers.

Together these were 16 probes that did not behave as they should. `KNOWN_CAUSES` and `KNOWN_BREAKS` are now empty. The tests fail if a fault comes back without an entry, and also if a listed entry no longer occurs.

Everything holds on every cell:
- A smaller sling angle to the horizontal never lowers the tension.
- More slings never raise the tension per sling at equal share.
- The two-leg, `SlingConfig` and DNV 2.7-1 outputs are exactly proportional to weight, and so is the 2.7-3 padeye load from 50 t, where its design factor is constant: the load per unit weight is the same at every mass from 50 t, for each class and leg count.

The Deckhand tool `sling_tension` matches the table **exactly at all 24 nodes checked**. Nine spot checks (H1 to H8 below) agree with hand calculations.

Screening result. Verify with a qualified engineer before use.

## Tables

| Table | Cells | Function called per cell | Axes (values after refinement) |
|---|---:|---|---|
| `two_leg` | 3,948 | `specialized.rigging.statics.calculate_two_leg_sling_forces` (ported by the Deckhand tool) | load 1–100,000 kN (6), leg angle from vertical 0–89.9° (658) |
| `sling` | 58,905 | `orcaflex.installation_analysis.SlingConfig.calculate_sling_tension`, 1 to 6 slings as columns | weight 10–10,000 kN (9), DAF 1.0–2.5 (11), sling angle from horizontal 5–89° (35), input SKL 1.0–1.5 (17) |
| `rsl_271` | 660 | `structural.sling_load_components.resultant_sling_load` (DNV 2.7-1), 2 to 6 legs as columns | weight 1–10,000 (5), sling angle from vertical 0–45° (132) |
| `dnv273` | 19,980 | `lifting_lug.code_checks.dnv_273_load_factors`: product of the factors, classes R60, R45, R30 × 1 to 4 legs as columns | gross mass 0.5–5,000 t (185), sling angle from vertical 0–60° (9), SKL 1.0–1.5 (12) |
| `n001` | 1,240 | `lifting_lug.code_checks.n001_dynamic_factor`, `n001_load_factors` and `lift_dynamic_factor`, onshore, inshore and offshore as columns | static hook load 0.5–10,000 t (310), SKL 1.0–1.5 (4) |

- **Ranges.** Each axis covers what the function accepts:
  - two-leg angle: [0, 90);
  - `SlingConfig` angle: (0, 90);
  - 2.7-1: 0–45°;
  - 2.7-3: 0–60°.

  Each axis edge sits at a value the function accepts. The DAF axis runs to 2.5, above the Table 16-1 offshore value at 3 t (2.44). The SKL axes start at 1.0, below the leg-count minima, so the tables show what each function does with too small an SKL.
- **Counts are columns.** Sling and leg counts are columns, not an axis, because the sweep tool refines every axis by midpoints. The same applies to the classes and locations.
- **`sling` hook load.** The hook load given to `SlingConfig` is weight × DAF, because the module has no DAF input. Each count n gets the equal share 1/n (no CoG input) and `allow_equal_load_share=True`. It also gets the module's leg-count SKL minimum (1.1, 1.1, 1.33 for 2, 3, 4 slings; 1.0 otherwise), the default tilt factor 1.05, and the default required factor 4 on a fixed MBL of 2,000 kN (the pass flag).
  - The SKL is always given explicitly, with a fixed reason string. Without one the module refuses angles above 60° from horizontal and more than 4 slings. The reason changes no number.
- **`dnv273`.** The output `rsf_over_weight_<class>_n<legs>` is the padeye load per unit weight, at the equal share 1/legs: design factor × 1.2 × SKL × share / cos v (× 1.4 alone for one lift point).
  - The cell is NaN where the module refuses the SKL, below 1.1 for 2 or 3 legs and below 1.25 for 4. `skl_accepted_n<legs>` records this.
- **`n001`.** `factor_<location>` is DAF × SKL × 1.30 × 1.30, the lift-point factors of `n001_load_factors`.
- **Edge probes.** The axes carry each table edge and the value one part in 1e9 beside it:
  - Table 16-1 rows at 3, 100, 300, 1,000 and 2,500 t;
  - the 2.7-3 constant design factor from 50 t;
  - the SKL minima 1.1, 1.25 and 1.33.
- **Refinement.**
  - `two_leg`: midpoints where log10(T/W) changes by more than 0.002.
  - `rsl_271`: where two-leg RSL/W changes by more than 0.0138.
  - `dnv273`: where the R60 design factor changes by more than 0.01 or an SKL refusal flag flips.
  - `n001`: where any DAF changes by more than 0.005.
  - `sling`: where a pass flag flips.
  - `sling` and `dnv273` reached their caps (60,000 and 20,000 cells).

## How to read the tables

Rebuild them with `python scripts/lookup/build_sling_table.py`, which takes about 30 s. The tables go to `reports/lookup/sling/` (CSV, Parquet when pyarrow imports, and a `.meta.json` sidecar). `docs/lookup/sling/summary.json` holds the counts, hand cells, Deckhand comparison, accuracy and probes.

- **Interpolating.** Use `digitalmodel.lookup.sling.lookup_sling(table, outputs, **point)`. It interpolates multilinearly.
  - **Accepted inputs.** Each swept input must be a finite real number: a Python `int` or `float` (or another `numbers.Real`, or `decimal.Decimal`), a NumPy integer or floating scalar, or a 0-d array holding one. Angles may be zero; every other input must be positive. Everything else raises `ValueError`: NaN, infinity, an `int` too large for a float, booleans of any kind (Python, `numpy.bool_`, boolean or object-dtype boolean arrays), complex numbers, `timedelta64` and `datetime64`, strings, `None`, `pandas.NA`, dates and times, masked values, and arrays of one or more dimensions. A missing swept input raises `KeyError`. Any other key goes to `digitalmodel.lookup.lookup`, which refuses it with `ValueError`, because these tables fix no input (for example `location="onshore"`).
  - Its result has `trusted = False` when the point is outside the grid, when the cell straddles a pass flag (`sling`) or an SKL refusal (`dnv273`), when it straddles a Table 16-1 row edge (`n001`: 100, 300, 1,000 or 2,500 t, listed in `steps_crossed`), or when a requested output is NaN at a weighted corner (`nan_outputs`) or is not finite (`non_finite`), because the module refuses the input there (for example four legs at SKL 1.20). Call the function directly there.
  - Why the row edges matter: 300.00000015 t lies between the nodes 300 t (row 100–300 t, offshore DAF 1.25) and 300.0000003 t (row 300–1,000 t, 1.20). Interpolation gives 1.225, against 1.20 from the function, 2.08 % high. The lookup now marks that cell untrusted. On a node, the value is the function's own and is trusted.
  - An output name that the table lacks raises `KeyError`. `build_table` raises `ValueError` on a grid key that is not an axis of the table.
  - `digitalmodel.lookup.spread` gives the range over the neighbouring cells.
- **Scale-free columns.** Use `two_leg.tension_over_load` (T/W) and `rsl_271.rsl_over_weight_n<legs>`, then multiply by the weight. Scaling by weight is exact at a nodal angle, because those outputs are proportional to weight. Between angle nodes the interpolation is not exact: at 2.5° from vertical, two-leg T/W interpolates to 0.5009549594 from the 0° and 5° nodes, against 0.5004763426 = 0.5 / cos 2.5° directly (9.6e-4 high). The `dnv273` outputs are already per unit weight.
- **Angles.** `two_leg`, `rsl_271` and `dnv273` measure the angle from vertical; `sling` measures it from horizontal, as each function does.
- **Interpolation accuracy.** 400 random points per row, compared with a direct call:

| Output | Trusted points | Median error | 99th percentile | Max |
|---|---:|---:|---:|---:|
| `two_leg` T/W | 400 | 5.3e-6 | 9.4e-4 | 9.6e-4 |
| `sling` tension, 4 slings | 230 (170 straddle a pass flag) | 5.2e-4 | 1.2e-2 | 1.2e-2 |
| `rsl_271` RSL, 3 legs | 400 | 5.0e-6 | 9.5e-4 | 9.6e-4 |
| `dnv273` R60, 4 legs, SKL 1.25 | 400 | 3.3e-3 | 7.6e-3 | 7.6e-3 |
| `n001` offshore DAF | 400 | 0 | 1.0e-5 | 1.1e-5 |

The `sling` errors are interpolation error only: the module's tension is unrounded since #6545. Before that fix the median was 9.6e-4, because it included the 0.1 kN rounding.

In the run recorded in `summary.json`, a lookup took 19.3–84.3 µs and a direct call 3.3–76.7 µs (means over each accuracy row). Timings vary from run to run. These functions are closed-form, so the table's value is the map of the regimes, not speed.

## Invariants

168 declared invariants. Each holds on every cell or neighbouring pair.

- **`two_leg`** (7).
  - T does not fall as the angle from vertical rises, so a smaller angle to the horizontal never lowers it.
  - T ∝ W.
  - V = W/2 exactly, and the horizontal components cancel.
  - T ≥ W/2, and T² = V² + H².
  - No NaN.
- **`sling`** (54). For each of 1 to 6 slings:
  - T does not rise with the angle from horizontal, and does not fall with SKL or DAF.
  - T ∝ weight and T ∝ DAF, exactly (relative tolerance 1e-12). The first build also had two checks within the 0.1 kN rounding; they were dropped once #6545 removed the rounding.
  - The share is 1/n.
  - The SKL used is max(input, leg-count minimum).
  - A pass needs the input SKL at or above the minimum.

  Across counts, T(n + 1) ≤ T(n) at equal share, for n = 1 to 5. Also no NaN.
- **`rsl_271`** (16).
  - RSL does not fall as the angle from vertical rises.
  - RSL ∝ weight.
  - RSL does not rise with more legs, and 5 and 6 legs equal 4 (the module counts more than 4 as 4).
  - No NaN.
- **`dnv273`** (72).
  - Per unit weight, the load does not rise with mass, and does not fall with the angle from vertical or with SKL.
  - At equal share, 3 legs ≤ 2 legs and 4 legs ≤ 3 legs.
  - R30 ≤ R45 ≤ R60.
  - From 50 t the load per unit weight is the same at every neighbouring pair of masses, for each class and 1 to 4 legs (12 checks), so the load is proportional to weight there. A NaN next to a finite value breaks it. For example, R60 with 4 legs at 30° and SKL 1.25 is 2.2 × 1.2 × 1.25 / (4 cos 30°) = 0.9526279442 at both 50 and 100 t.
  - Each class has a finite load exactly where the SKL is accepted, for 2 to 4 legs (9 checks).
  - The SKL is refused exactly below 1.1 (2 or 3 legs) or 1.25 (4 legs).
  - No NaN in the design factors.
- **`n001`** (19).
  - The DAF does not rise with hook load, and DAF ≥ 1.
  - Onshore ≤ inshore ≤ offshore.
  - The factor ∝ SKL and equals DAF × SKL × 1.69.
  - `lift_dynamic_factor` returns the same DAF.
  - Below 3 t the DAF equals the 3 t value.
  - No NaN.

**Why weight is not proportional in `dnv273` below 50 t.** The 2.7-3 design factor falls with mass (Table 3-4 slope term below 50 t), so the padeye load is proportional to weight only from 50 t, where the factor is constant. That is the code, not a break. The invariant is checked where it applies.

**One lift point against two legs (`dnv273`).** The single lift point (factor 1.4) hangs vertically. Two legs at 60° from vertical already carry the full weight each before any factor (W / (2 cos 60°) = W). So at 60° and SKL 1.5, the two-leg multiplier on the common design factor is 1.2 × 1.5 × 0.5 / cos 60° = 1.8, against 1.4 for one point. With the design factor, at R60 and 50 t (2.2), the padeye load per unit weight is 2.2 × 1.2 × 1.5 / (2 cos 60°) = 3.96 for two legs and 2.2 × 1.4 = 3.08 for one point (`dnv273_cell(50, 60, 1.5)`). That is physics, not a break, and the "more legs" check starts at two legs. In `SlingConfig`, a single sling is given the same angle as the others (its convention), so the check there runs from one sling.

## Hand calculations

The module value is in `summary.json` (`hand_cells`). Every cell is a table node.

| Cell | Inputs | Hand calculation | Hand | Module |
|---|---|---|---:|---:|
| H1 | two legs, W 100 kN, 30° from vertical (Deckhand example) | T = 50 / cos 30° = 50 / 0.866025 | 57.7350 kN | 57.7350 |
| H2 | two legs, W 1,000 kN, 60° from vertical | T = 500 / cos 60° = 500 / 0.5 | 1,000 kN | 1,000.0 |
| H3 | `SlingConfig`, 4 slings, W 1,000 kN, DAF 1.0, 60° from horizontal, SKL input 1.0 | static 1,000 × 0.25 / sin 60° = 288.675135; SKL max(1.0, 1.33) = 1.33; × 1.33 × 1.05 = 403.134825. Fails: SKL input below the minimum | 403.134825 kN | 403.134825 |
| H4 | `SlingConfig`, 2 slings, W 100 kN, DAF 1.3, 45°, SKL 1.2 | hook 130; static 130 × 0.5 / sin 45° = 91.923882; × 1.2 × 1.05 = 115.824091. Passes: 2,000 / 115.824 = 17.3 ≥ 4 | 115.824091 kN | 115.824091 |
| H5 | DNV 2.7-1, W 100, 3 legs, 30° from vertical | 3 × 100 / (2 × 0.866025) | 173.2051 | 173.2051 |
| H6 | DNV 2.7-3, R60, 20 t, 4 legs, SKL 1.25, 30° | DF = 1.4 + 0.8 √(50/20) = 2.664911; × 1.2 × 1.25 × 0.25 / 0.866025 | 1.153940 | 1.153940 |
| H7 | N001, 50 t, offshore, SKL 1.0 | DAF = 1 + 0.25 √(100/50) = 1.353553; factor × 1.3 × 1.3 | 1.353553; 2.287505 | 1.353553; 2.287505 |
| H8 | N001, 50 t, inshore | 1.07 + 0.05 √2 | 1.140711 | 1.140711 |

The tests also check each Table 16-1 row just above its lower edge (100, 300, 1,000 and 2,500 t) against the printed values.

## Deckhand tool

The tool `sling_tension` (server aceengineer 1.0.0, commit c6f946f) is a JavaScript port of `calculate_two_leg_sling_forces`. It was called on the live service at 24 `two_leg` nodes: 20 drawn with seed 214 and the four corners. All 24 tensions, vertical components and horizontal components are equal to the module's to the last bit.

23 of the 24 carry the tool's unit warning, because its ordinary range is 0–45° and 1–10,000 kN and most of the drawn nodes lie outside it. The tool refuses booleans: `load_kn: true` returned "Input refused. load_kn: must be a number", so #6350 did not reach it. The tool covers only the two-leg statics. No Deckhand tool calls `SlingConfig`, the 2.7-1 RSL, or the 2.7-3 or N001 factors. The cells are in `tests/lookup/data/sling_deckhand_cells.json`.

## Sources of the values

Values only, checked on public primary or publisher copies. A value not found in two sources is marked assumed. No standard text is reproduced.

| Value in the module | Confirmed by | Status |
|---|---|---|
| DNVGL-ST-N001 Table 16-1 DAF: ≤ 100 t onshore 1.10, inshore 1.07 + 0.05 √(100/SHL), offshore 1 + 0.25 √(100/SHL); rows 100–300, 300–1,000, 1,000–2,500 and > 2,500 t; take 3 t for lighter objects | DNV-OS-H205 *Lifting Operations* (April 2014), Table 3-1, p. 18 (the predecessor whose lifting rules N001 took over; DNV public PDF). Linde Engineering standard LS 180-02 (Issue 01/04.2021), Table 4 "DAF factors according to DNVGL-ST-N001", p. 14. Same values in both | confirmed |
| DNV 2.7-1 resultant sling load 3 R g / ((n − 1) cos v), n from 2 to 4 | ABS *Guide for Certification of Offshore Containers* (Feb 2020), 2-3/2.4.1, p. 37. Univ. Gadjah Mada, *J. Mechanical Design and Testing* 3(2), 2021, Eq. (2), p. 107, citing DNV 2.7-1 | confirmed |
| DNV 2.7-1 sling angle limit 45° from vertical | not found in the two sources above | assumed |
| N001 load factor 1.30 (16.8.2.4) | DNV-OS-H205 (2014) 5.1.2.3 only | assumed |
| N001 consequence factor 1.30 for lift points (Table 16-5) | not checked against a public text | assumed |
| DNV 2.7-3 (2011) Table 3-4 design factor, 1.2 and 1.4 lift-point factors, SKL minima 1.1 / 1.1 / 1.25 (`lifting_lug.code_checks`) | no free official text (the standard is behind a sign-in) | assumed |
| DNVGL-ST-E273 (2016) SKL minima 1.1 / 1.1 / 1.33 for matched slings (`orcaflex.installation_analysis`) | no free official text | assumed |
| API RP 2A-WSD 2.4.2.f factor 4 on sling MBL (`SlingConfig` default) and tilt factor 1.05 | not checked; the module itself calls 1.05 a project assumption | assumed |

**Two modules, two four-leg SKL minima.** `lifting_lug.code_checks` uses 1.25 for 4 legs (DNV 2.7-3, 2011). `orcaflex.installation_analysis` uses 1.33 (DNVGL-ST-E273, 2016, matched slings). They cite different editions, and neither value could be checked on a public text. For information, DNV-OS-H205 (2014) 3.3.2.5 gives 1.25 for statically indeterminate four-point lifts with cable-laid slings. That is a marine-operations rule, not the portable-unit standard. No issue was opened.

## Limits

- `sling` covers centred lifts at the equal share only. A CoG offset (`most_loaded_share`, or `lift_points_m` with `cog_offset_m`) is not swept.
- `SlingConfig` accepts a zero hook load and returns a zero tension that does not pass. A probe records this; it is not a break.
- The `sling` and `dnv273` grids stopped at their caps after 2 and 5 refinement passes. A finer `sling` grid needs a larger cap; one cell (six `SlingConfig` calls) took about 68 µs in the recorded run (timings vary with machine load).
