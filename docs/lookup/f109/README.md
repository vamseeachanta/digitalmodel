# On-bottom stability (DNV-RP-F109 absolute method) as a lookup table (P14 module 7)

**Answer.** The table holds 145,200 cells (18,000 in the base grid). One invariant breaks, for one
cause: **larger waves raise the stability ratio** in 147,148 of the 528,000 neighbouring pairs
along Hs (37,004 for clay). In every one of those pairs the smaller-wave cell is in the module's
low-KC branch with current above the wave amplitude (KC* < anchor, M > 1). The larger-wave cell need
not be: 5,264 pairs end at KC* >= 4 and 848 end at M <= 1. For example, clay with W_s 50, D 0.5,
Tp 11, V_ref 1 and mu 0.1: raising Hs from sqrt(0.5) to 1 m takes KC* from 3.36458 to 4.75824,
out of the branch, and the ratio still rises, from 0.007039 to 0.007286. In the branch the
horizontal peak load goes as (U* + V*)^2 / U*, which falls as the wave grows and is unbounded as
the wave vanishes. That is issue #6253. No other invariant breaks in any cell: more weight never lowers the ratio, more current never
raises it, more friction never lowers it, and a rougher seabed (coarse sand to clay) keeps its
order. Six hand-calculated cells agree with the table to the rounding of the hand figures (largest
difference 2.4e-6, relative). Twelve outputs of the Deckhand tool `stability_weight` agree with the
table to 0.0 relative difference, and the governing check matches in all 12. In 11 the verdict
matches. In the 12th the tool withholds its verdict, because the loads are below its 0.1 N/m unit
check.

**The verdicts are the module's, not DNV-RP-F109's.** The table holds C_H 2.5, C_Z 1.5 and KC
anchor 4 in every cell: the module's test values, not the RP's Tables 3-9 and 3-10, which depend on
M* and K*. The difference runs both ways and depends on M*, K* and mu;
no simple rule in current or K* says which way. At mu 0.6, where the table's demand is
2.5/0.6 + 1.5 = 5.67 q, the RP's demand (C*_Y/mu + C*_Z, October 2010 edition, Tables 3-9 and
3-10 at their nodes) is higher at M* 0, K* 10 (12.43 q), at M* 0.4, K* 5 (9.41 q) and at M* 0.6,
K* 10 (6.37 q). It is lower at M* 0, K* 100 (3.79 q) and with strong current (M* 1, K* 5: 4.96 q;
M* 2, K* 10: 3.47 q). So a table verdict can differ from an RP verdict either way, and a
`stable_` pass is not an RP pass (see "Values and sources").

Generalised lateral stability (clause 3.5) is OPEN in the module, so it has no table.

## How to read the table

```python
from digitalmodel.lookup import f109 as F

table = F.build_table()                           # about 20 s; or read_csv(...) of a saved one
r = F.lookup_stability(table, ["ratio_clay", "required_clay"],
                       W_s=1800, D=0.6, Hs=5.5, Tp=12, V_ref=0.8, mu=0.5)
r.values    # stability ratio W_s / W_required (pass if >= 1) and the required weight, N/m
r.trusted   # False outside the grid, across the low-KC switch or at a NaN corner
r.verified  # True if the values are a direct call at the point (every pass is)
r.flags     # {"low_kc": False}: True means the cell is in the branch of #6253
```

* **Accepted inputs.** The six axes take real numbers: Python or NumPy ints and floats (`int32`
  included), or a 0-d array of one. `True`, `numpy.bool_`, text such as `"7"`, `timedelta64`,
  complex, `None` and longer arrays raise `TypeError` in both `lookup_stability` and `f109_cell`
  (a bool would otherwise read as 1.0 and get past the module's refusal of booleans). NaN and
  infinity raise `ValueError`. `outputs` is a list of names; a single string raises `TypeError`.

* **No unconfirmed pass.** Interpolation can put a failing pipe above 1: in the seeded sample of
  Table 2, 3 of the 793 trusted points did. Draw 28 is in the low-KC branch (interpolated clay
  ratio 19.21 against a direct 0.9438); draws 193 (1.0054 against 0.9931) and 375 (1.0142
  against 0.9771) are outside it. Two separate points show the same: W_s = 50 N/m, D = 0.1 m,
  Hs = 0.5 m, Tp = 4 s, V_ref = 0.0625 m/s, mu = 0.2 gives 12.98 against 0.759 (low KC), and
  W_s = 3,040 N/m, D = 0.5 m, Hs = 4 m, Tp = 11 s, V_ref = 0.75 m/s, mu = 0.6 gives 1.0104
  against 0.9917. So `lookup_stability` calls `f109_cell` at the point whenever an interpolated
  demand passes in any requested form: ratio at least 1, utilisation at most 1, or
  `required_<soil>` (or `log10_required_<soil>`) at most `W_s`, each asked for alone. It then
  returns the direct values with `verified` True; in the seeded sample that is 366 direct calls
  for the ratio, the required weight or its log alone, with no false pass left. A demand that is
  not a number (a missing column) is confirmed the same way. An interpolated fail is returned as
  is: it can be a false fail, never a false pass. `verify=False` gives the raw interpolation.
* **Verdicts are never interpolated.** `stable_` and `governing_` are a boolean and a name, so
  asking for them (the default output set includes them) makes the lookup a direct call.
  With `verify=False` they raise `ValueError`. The shared lookup core holds bool and text columns
  as flags (#6527); `lookup_stability` adds them back to the default outputs and keeps them out of
  `r.flags` and `r.flag_boundary`, so a cell that spans pass and fail is not untrusted for that
  reason. Only the low-KC switch is a regime change for the interpolation.
* **Only the six axes.** Any other keyword (`gamma_SC`, `depth_m`, `C_H`, ...) raises
  `ValueError`, because the table holds it fixed; call `f109_cell` to change it. `W_s <= 0`
  raises `ValueError`, and an unknown output raises `KeyError`.

* **Axes.** `W_s` is the submerged weight, N/m. `D` is the coated outside diameter, m. `Hs` is the
  significant wave height, m, and `Tp` the peak period, s. `V_ref` is the current at 3 m above the
  seabed, perpendicular to the pipe, m/s. `mu` is the pipe-soil friction.
* **Soil types are columns.** Each cell holds four results, one per seabed roughness: `_clay` (silt
  and clay, z0 5e-6 m), `_fine_sand` (1e-5 m), `_medium_sand` (4e-5 m) and `_coarse_sand`
  (1e-4 m). Soil enters only through the roughness of the current profile. Friction is its own axis.
* **Columns per soil.** `ratio_` (W_s / W_required), `util_` (1 / ratio), `required_` (N/m),
  `F_H_`, `F_Z_` (peak horizontal and vertical loads, N/m), `V_star_` (diameter-mean current),
  `M_` (V*/U*), `stable_` and `governing_`. Columns shared by all soils: `Us`, `Tu`, `k_U`,
  `U_star`, `T_star`, `KC`, `C_H_used`, `low_kc` and `steepness` (Hs over the deep-water length at
  Tp; above about 1/15 the sea state is not physical, and those cells are kept for completeness).
* `lookup_stability` interpolates log10 of the required weight, then divides into the point's own
  W_s. So the ratio is exact along W_s, because W_required does not depend on W_s. It refuses a
  NaN or infinite input, as the generic `lookup` also does (#6170).
* **Uplift never governs.** With no passive resistance, the lateral requirement F_H/mu + F_Z is
  never below the uplift requirement F_Z, so `governing_` is `absolute_lateral` in every cell.
* **Factored use.** The table is unfactored (gamma_SC = 1). Divide a ratio by gamma_SC for the
  factored ratio (passing `gamma_SC` to `lookup_stability` raises `ValueError`, so it is never
  silently dropped).

| Axis | Base values | Refined (count) |
|---|---|---|
| W_s, N/m | 50, 500, 5,000, 20,000 | 4 |
| D, m | 0.1, 0.25, 0.5, 1.0, 1.5 | 10 |
| Hs, m | 0.5, 1, 2, 4, 7, 10 | 11 |
| Tp, s | 4, 6, 8, 11, 15, 20 | 11 |
| V_ref, m/s | 0, 0.25, 0.5, 1.0, 1.5 | 6 |
| mu | 0.1, 0.2, 0.4, 0.6, 1.0 | 5 |

Table 1: Axes. Midpoints are geometric, except on V_ref. Refinement adds a midpoint where log10
of the required weight of clay or coarse sand changes by more than 0.15 between neighbours, or
where the low-KC switch flips. Two passes ran; the 150,000-cell cap stopped further passes.

**Fixed inputs.** Water depth 40 m. Sea water 1,025 kg/m3. Current reference height 3 m, heading
90 degrees. Sea state 3 h, k_T = 1 (T* = Tu). C_H = 2.5, C_Z = 1.5 and KC anchor 4: these are the
values in the module's own tests, not values from DNV-RP-F109 Tables 3-9 and 3-10, which the module
leaves to the user. No passive resistance, no load reduction.

**Interpolation error** of the clay ratio against a direct call, at 1,000 random points
(log-uniform on W_s, D, Hs, Tp and mu):

| Points | Count | Median | 99th percentile | Max |
|---|---|---|---|---|
| trusted, outside the low-KC branch | 485 | 1.7 % | 7.4 % | 8.6 % |
| trusted, all | 793 | 2.3 % | 87 % | 1,935 % |
| cell spans the low-KC switch | 207 | 3.2 % | 28 % | 62 % |

Table 2: Interpolation error of the raw interpolation (`verify=False`). The large errors are all in the low-KC branch, with very weak waves
(KC* below 1) and a small current. There the module's load is singular (#6253), and it bends
sharply between V_ref = 0 and 0.125 m/s. Use a direct call there. In the last build one raw
lookup took about 400 µs and one direct call about 1,070 µs. The default lookup verified 366 of
the 1,000 points (every interpolated pass) and then averaged about 1,090 µs, so it saves time only
where most points fail. After verification no point of the sample passes falsely.

## What each cell calls

Each cell calls the module. No step of the stability check is re-implemented:

1. `subsea.pipeline.free_span.wave_velocity.compute_wave_velocity` gives Us and Tu at the pipe
   centre (JONSWAP, linear wave theory);
2. U* = k_U Us, with k_U = 0.5 (sqrt(2 ln tau) + 0.5772 / sqrt(2 ln tau)), tau = 10,800 s / Tu.
   This is approximately (Gumbel) the expected largest of tau Rayleigh amplitudes when Us = 2 sigma. T* = Tu. These two
   lines are the table's own arithmetic, because the module takes U* and T* as inputs;
3. `dnv_rp_f109.diameter_mean_current` gives V* for each roughness;
4. `dnv_rp_f109.low_kc_horizontal_coefficient` gives C_H = 2.5 x 4 / KC* where KC* < 4;
5. `dnv_rp_f109.absolute_peak_loads` gives F_H = C_H q and F_Z = C_Z q, with
   q = 0.5 rho D (U* + V*)^2;
6. `dnv_rp_f109.absolute_stability_margin` gives the required weight
   max(F_H/mu + F_Z, F_Z) (gamma_SC 1), the utilisations and the ratio.

## Invariants

On every cell: no NaN or infinite output; ratio_clay <= ratio_fine_sand <= ratio_medium_sand <=
ratio_coarse_sand (a rougher bed slows the current below the 3 m reference height, and D <= 1.5 m);
ratio x utilisation = 1, and stable exactly when the utilisation is at most 1.

Along every grid line, for each soil: the ratio does not fall as W_s rises; it does not rise as Hs
or V_ref rises; it does not fall as mu rises.

| Invariant (each of 4 soils) | Pairs or cells checked | Breaks |
|---|---|---|
| no NaN; soil order; ratio x utilisation = 1 | 145,200 cells | 0 |
| more weight never lowers the ratio | 108,900 | 0 |
| larger waves never raise the ratio | 132,000 | clay 37,004; fine sand 36,932; medium sand 36,704; coarse sand 36,508 |
| more current never raises the ratio | 121,000 | 0 |
| more friction never lowers the ratio | 116,160 | 0 |

Table 3: Invariant results. All 147,148 breaks have the cause `low_kc_current`
(`F.break_cause`): the smaller-wave cell is low-KC with M > 1. The larger-wave cell is outside the
branch (KC* >= 4) in 5,264 of them and has M <= 1 in 848 (never both). The base grid alone gives 18,244
breaks, with the same cause. Without current, larger waves always lower the ratio. 57,960 cells
are in the low-KC branch. The clay ratio is at least 1 in 66,329 cells.

## Hand checks

Depth 40 m, rho 1,025 kg/m3, z_ref 3 m, C_H 2.5, C_Z 1.5, KC anchor 4, gamma_SC 1. Us and Tu
come from the module's spectral helper. The test recomputes them with its own JONSWAP integration
and dispersion solver, and they agree to better than 3e-10, relative, for these gamma = 1 sea states
(largest 2.07e-10, Tu of H5: 17.2063111920 against 17.2063111956 s)
(and within 0.11 % for gamma 3.2 to 5, where the test normalises with 1 - 0.287 ln gamma). V* = V_ref [(1 + 1/x) ln(1 + x) - 1] / ln(1 + z_ref/z0), with x = D/z0.

* **H1 (clay, KC 19).** W_s 500, D 0.5, Hs 4, Tp 11, V_ref 0.5, mu 0.6. Us = 0.445073 m/s,
  Tu = 11.0613 s. tau = 10,800 / 11.0613 = 976.37, sqrt(2 ln tau) = 3.71048,
  k_U = 0.5 (3.71048 + 0.15556) = 1.93302, U* = 0.860336 m/s, KC* = 0.860336 x 11.0613 / 0.5 =
  19.03 (above 4, so C_H = 2.5). x = 1e5: (1.00001)(11.512935) - 1 = 10.513050, over ln(600,001)
  = 13.304687, gives 0.790176, so V* = 0.395088 m/s. q = 256.25 x (1.255424)^2 = 403.873 N/m,
  F_H = 1,009.68 and F_Z = 605.810 N/m. W_req = 1,009.68 / 0.6 + 605.810 = 2,288.62 N/m.
  **Ratio = 500 / 2,288.62 = 0.218473.** Table 0.21847274.
* **H2 (no current).** W_s 5,000, D 1.0, Hs 7, Tp 15, V_ref 0, mu 0.2. Us = 1.119022, Tu = 13.8056,
  tau = 782.29, k_U = 1.90420, U* = 2.130838, KC* = 29.4. q = 512.5 x 2.130838^2 = 2,326.99,
  F_H = 5,817.48, F_Z = 3,490.49. W_req = 5,817.48 / 0.2 + 3,490.49 = 32,577.88.
  **Ratio = 0.153478.** Table 0.15347837.
* **H3 (coarse sand, M 3).** W_s 500, D 0.25, Hs 2, Tp 8, V_ref 1.0, mu 0.4. Us = 0.112590,
  Tu = 8.93132, k_U = 1.96044, U* = 0.220726, KC* = 7.89. x = 2,500: 1.0004 x 7.824446 - 1 =
  6.827576, over ln(30,001) = 10.308986, gives V* = 0.662294. q = 128.125 x 0.883020^2 = 99.902,
  F_H = 249.755, F_Z = 149.853, W_req = 624.388 + 149.853 = 774.241. **Ratio = 0.645794.**
  Table 0.64579413. The clay ratio at the same inputs is lower, 0.547731, as the order requires.
* **H4a and H4b (low KC, the break of #6253).** W_s 500, D 0.5, Tp 6, V_ref 1.0, mu 0.6, clay.
  Tu = 7.40007 for both, tau = 1,459.44, k_U = 1.98424, V* = 0.790176.
  Hs 0.5: Us = 0.00962677, U* = 0.0191018, KC* = 0.282710, C_H = 10 / 0.282710 = 35.3719,
  q = 256.25 x 0.809278^2 = 167.826, F_H = 5,936.33, F_Z = 251.739, W_req = 9,893.89 + 251.739 =
  10,145.63, **ratio = 0.0492823** (table 0.049282305).
  Hs 1.0: Us = 0.0192535, U* = 0.0382037, KC* = 0.565420, C_H = 17.6860, q = 175.842,
  F_H = 3,109.94, F_Z = 263.763, W_req = 5,183.23 + 263.763 = 5,447.00, **ratio = 0.0917937**
  (table 0.091793724). Doubling Hs nearly doubles the ratio.
* **H5 (large pipe, storm).** W_s 20,000, D 1.5, Hs 10, Tp 20, V_ref 1.5, mu 1.0, clay.
  Us = 1.928533, Tu = 17.2063, tau = 627.68, k_U = 1.87512, U* = 3.616233, KC* = 41.5. x = 3e5:
  11.611583 / 13.304687 = 0.872744, V* = 1.309116. q = 768.75 x 4.925349^2 = 18,649.15,
  F_H = 46,622.87, F_Z = 27,973.72, W_req = 74,596.60. **Ratio = 0.268109.** Table 0.26810874.

## Deckhand tool against the table

The Deckhand MCP tool `stability_weight` (server commit c6f946f9, a JavaScript port of
`absolute_stability_margin`) was called on 23 Dec 2026 at 12 table nodes, with each node's peak
loads, W_s, mu and gamma_SC 1. The nodes cover all four soils, no current, low KC and ratios from
0.049 to 2,574. Required weight, ratio and utilisation agree to 0.0 relative difference, and the
governing check matches in all 12. In 11 cells the verdict matches. In the 12th (W_s 50, D 0.1,
Hs 0.5, Tp 4, no current) the loads are 0.012 and 0.00013 N/m, below the tool's 0.1 N/m unit
check, so the tool warns and returns `is_stable: null`. That is the tool's design, not a
disagreement. The cells are in `tests/lookup/data/f109_deckhand_cells.json`.

## Values and sources

| Value | Used | Checked against | Status |
|---|---|---|---|
| Friction 0.2 on clay, 0.6 on sand (concrete-coated pipe), attributed to DNV-RP-F109 | not fixed: mu is an axis, 0.1 to 1.0 | Technical Toolboxes help, "Absolute Stability Method Analysis" (read); DNV-RP-F109 (October 2010) section 3.4.6, checked in review | two sources |
| Seabed roughness z0: silt and clay 5e-6, fine sand 1e-5, medium sand 4e-5, coarse sand 1e-4 m | soil columns | DNV-RP-F109 (October 2010) Table 3-1 (checked in review) | one source |
| k_U = 0.5 (sqrt(2 ln tau) + 0.5772/sqrt(2 ln tau)), tau = T/Tu, T = 3 h | step 2 | DNV-RP-F109 (October 2010) Eq. (3.15), checked in review. It is the Gumbel approximation of the expected maximum of tau Rayleigh amplitudes with Us = 2 sigma: at 1,000 amplitudes 1.9361 against 1.9280 from integrating the exact maximum distribution | one source |
| T* = Tu (k_T = 1) | step 2 | departs from DNV-RP-F109 (October 2010) Eq. (3.16) (checked in review), which raises k_T above 1 where Tn/Tu <= 0.2 (here Tu above about 10.1 s, with Tn = sqrt(40 / 9.80665) = 2.020 s). T* enters only KC*, so cells outside the low-KC branch are unchanged; inside it a smaller KC* raises C_H | **assumed**, departs from the RP |
| C_H 2.5, C_Z 1.5, KC anchor 4 | fixed | the module's own tests; not Table 3-9 or 3-10 values. In the 2010 edition (Tables 3-9 and 3-10, checked in review) C*_Y and C*_Z depend on M* and K*, and the low-K* rule is anchored at K* = 2.5. At M* 0 they fall with K*: C*_Y 4.55, 2.40, 2.15, 1.52 and C*_Z 4.85, 2.26, 2.01, 1.26 at K* 10, 40, 50, 100. Demand per unit q at mu 0.6 is then 12.43, 6.26, 5.59 and 3.79 q, against the table's 2.5/0.6 + 1.5 = 5.67 q; at mu 0.2, K* 100 it is 8.86 q against 14.00 q | not a code value; **higher or lower demand than the RP** |
| gamma_SC 1 | fixed | unfactored by choice | not a code value |
| JONSWAP, gamma from Tp/sqrt(Hs) | module | the module's spectral helper (unchanged) | module |

Table 4: Sources. No licensed text is quoted. The values marked "checked in review" were read in
review from the October 2010 edition; the 2021 edition, which the module manifest names, was not
read. The Deckhand tool says it follows the October 2010 edition,
amended November 2011.

## Not covered

Generalised and dynamic lateral stability (OPEN in the module); passive resistance (F_R = 0); load
reduction factors; Hs = 0 (the zero-wave limit is OPEN: the cell refuses it); flotation; other
water depths (40 m only); and the separate DNV-RP-E305 regular-wave path (`e305_simplified`).

## Rebuild

```
python scripts/lookup/build_f109_table.py [--capture-deckhand https://www.aceengineer.com/api/mcp]
```

The build takes about 20 s, plus the timing sample. The table (CSV 137 MB, Parquet 19 MB) and the
violation list go to `reports/lookup/f109/`, which git ignores. The numbers in this README come
from `summary.json`; timings vary from run to run.
