# Submerged weight and specific gravity lookup table (P14 module 17)

**Answer.** The table has 284,310 cells of the submerged weight and specific gravity of a coated pipe. The layers are steel, a corrosion coating, concrete and contents. No cell breaks an invariant: 0 breaks over 16 invariants. The Deckhand tool `submerged_pipe_weight` matches the table at all 24 nodes it was called at. Five hand calculations agree with the module to within their 6-figure rounding. When the table was first built, the out-of-range probes found three faults in the module's input checks (#6334, #6335, #6336). #6427 fixed them on main, and all nine probes are now refused. This PR does not change the module.

Build: `python scripts/lookup/build_submerged_weight_table.py`. It takes about 45 s and writes the table to `reports/lookup/submerged_weight/` (ignored by git) and this folder's `summary.json`. Code: `src/digitalmodel/lookup/submerged_weight.py`. Tests: `tests/lookup/test_submerged_weight_lookup.py`.

## What each cell calls

Each cell calls the module code and repeats no weight formula:

- `subsea.on_bottom_stability.e305_simplified.weight_build_up`, the layered build-up, with g = 9.81 m/s2. Its inputs are steel, corrosion coating, concrete and contents. The build-up's other terms are held at zero: inside corrosion allowance, water absorption of the concrete, marine growth, field joints and added mass.
- `subsea.on_bottom_stability.dnv_rp_f109.submerged_weight_per_meter`, the single-coating function that the Deckhand tool is ported from. Its gravity of 9.81 m/s2 is fixed inside the function. It is called with one coating of the same outer diameter and the same mass. That coating's density is the volume-weighted density of the corrosion coating and the concrete (column `equivalent_coating_density_kg_m3`), so the function must return the build-up's weight.

Specific gravity (`specific_gravity`) is the pipe's mass per metre over the mass of water it displaces: `weight_n_m / buoyancy_n_m` of the build-up. The pass/fail flag `sinks` means a positive submerged weight. 255,071 cells sink and 29,239 float. SG runs from 0.0978 to 7.26.

## How to read the table

Columns: the eight swept inputs, the nine held-constant inputs (`FIXED`), then the outputs `submerged_weight_n_m` (N/m, positive downward), `specific_gravity`, `mass_kg_m`, `buoyancy_n_m`, `outer_diameter_m`, the four layer masses (kg/m), `equivalent_coating_density_kg_m3`, `f109_submerged_weight_n_m` and `sinks`.

| Axis | Nodes | Range | Note |
|---|---|---|---|
| `concrete_m` | 10 | 0 to 0.15 m | radial |
| `steel_od_m` | 13 | 0.1143 to 1.524 m | steel outside diameter, 4.5 in to 60 in |
| `wall_m` | 9 | 0.005 to 0.040 m | |
| `corrosion_coating_m` | 3 | 0, 0.005, 0.010 m | radial, under the concrete |
| `corrosion_coating_density_kg_m3` | 3 | 900 to 1450 | |
| `concrete_density_kg_m3` | 3 | 2250 to 3400 | |
| `contents_density_kg_m3` | 3 | 0 (empty) to 1250 | |
| `water_density_kg_m3` | 3 | 1000 to 1050 | |

Steel density is held at 7850 kg/m3.

To read a value, call `lookup_weight(table, outputs, **point)`. It interpolates multilinearly.

Accepted inputs for `lookup_weight` and `cell`: finite real numbers, meaning int, float, NumPy integer and floating scalars, or a 0-d array of one. The steel OD, wall, steel, coating, concrete and water densities must be positive. The two thicknesses and the contents density may be zero. A 0-d array is unwrapped only when it is a plain `numpy.ndarray` of integer, floating or object dtype; the value then goes through the build-up's own input check. The following raise `ValueError`: NaN, inf, negative values, booleans (bare or wrapped in an array), `timedelta64` and `datetime64` (bare or as a 0-d array in any unit), masked values (`numpy.ma.masked` or any masked array, even unmasked), complex numbers, Decimal, strings and arrays with a dimension. In `cell`, a steel OD below `MIN_STEEL_OD_M` = 2⁻⁵¹¹ = 1.4916681462400413e-154 m, where D² falls below the smallest normal float (2⁻¹⁰²² = 2.2250738585072014e-308) and the areas lose resolution, also raises `ValueError`, as does a buoyancy below that smallest normal float (B = π/4 · OD² · ρw · g; at OD 0.508 m bare, that needs ρw below 1.1e-308 kg/m3), or a specific gravity that overflows (at OD 0.508 m, wall 0.02 m, bare and empty, ρw below about 6.6e-306 kg/m3). In both functions, a held-constant input (steel density 7850 and the zero terms) may be given only at its held value. A held input at any other value (a different steel density, marine growth, a corrosion allowance, added mass) and any other key (a misspelt name) raise `ValueError`, because the table and its F109 column cover the four layers only. If `result.trusted` is false, the point lies outside the grid or in a cell where `sinks` flips; call `cell(...)` directly there.

Interpolation error at 2,000 random points (seed 1717): 1,514 were trusted, and 486 fell in a cell where `sinks` flips.

| Output | Median | p99 | Max |
|---|---|---|---|
| SG, relative error | 0.10 % | 0.57 % | 0.95 % |
| W error over buoyancy | 0.11 % | 0.95 % | 1.9 % |

The weight is quadratic in the diameters, so interpolation is not exact along the geometry axes. Along the coating, concrete and contents density axes it is exact for W and SG, because both are linear in them. Along the water density axis it is exact for W, which is linear in water density, but not for SG, which varies as 1/ρw: for H1 at 1012.5 kg/m3 the mean of the 1000 and 1025 nodes is SG 1.17306805, and a direct call gives 1.17288926. W itself is not given as a relative error, because W passes through zero.

The column `equivalent_coating_density_kg_m3` is not interpolated. A bare node stores 0 there as a placeholder, so `lookup_weight` computes it from the requested coating and concrete annuli and returns 0 only for a bare pipe. `cell` uses the same function, `equivalent_coating_density`. It divides both ring areas by the thicker layer, so the areas cannot underflow: one layer of any positive thickness, down to 5e-324 m, gives that layer's density exactly.

A direct call takes about 15 µs and a table lookup about 1.4 ms (this build; timings vary by machine). The table is a coverage and invariant record; it is not a faster path.

Refinement: the sweep tool adds midpoints where `sinks` flips or where neighbouring SG values differ by more than 0.25. It ran 2 passes and then stopped at the 300,000-cell cap (`refine_capped`). Where candidates tie, the tool takes them in axis order, so the axes are ordered concrete first and the thin coating last, and the cap went to concrete, OD and wall. The density axes were not refined. W is linear in all four densities, and SG is linear in the three material densities; SG is not linear in water density (see above).

## Invariants (all 0 breaks)

The owner's two invariants:

- **Thicker concrete or denser contents never lower the submerged weight.** W is non-decreasing in `concrete_m` (255,879 neighbour pairs) and in `contents_density_kg_m3` (189,540 pairs). Every concrete density on the grid exceeds every water density.
- **SG rises with every added mass at fixed volume.** SG rises strictly with contents density, with concrete density where there is concrete, and with coating density where there is coating. Where a layer has no volume, its density must not change SG. W obeys the same rules.

The other checks:

- SG and W are non-increasing in water density.
- A thicker layer moves W with the sign of (layer density minus the density it displaces). This holds for concrete against water, for the steel wall against the contents (the wall grows inward), and for the corrosion coating against water in cells without concrete. A 900 kg/m3 coating in 1025 kg/m3 water lowers W.
  - The coating rule does not hold under concrete. There, a thicker coating also pushes the concrete ring outward and enlarges it, so W can rise even for a coating lighter than water. It can also fall: at 60 in × 20 mm, 25 mm concrete at 2250, empty, water 1025, adding 5 mm of 900 kg/m3 coating lowers W from −9603.0222 to −9623.0353 N/m. Of the 56,862 neighbour pairs along the coating axis with concrete and a 900 kg/m3 coating, W rises in 42,768 and falls in 14,094. The test `test_light_coating_under_concrete_still_adds_weight` keeps one rising case.
- The single-coating F109 function equals the layered build-up within 1e-12 of the buoyancy: |W(F109) − W(build-up)| ≤ 1e-12 × B, with B alone as the scale. The largest value on the table is 2.87e-15 × B (`f109_max_diff_over_buoyancy` in `summary.json`, 2.865037e-15). It occurs at OD 0.1143 m × 40 mm, 5 mm coating at 1450, no concrete, contents 625 and water 1000, where B = 119.04 N/m. Built on Linux aarch64 with Python 3.12. Python 3.11 gives 2.74e-15 × B (2.738793e-15), because `sum()` in the build-up is compensated from 3.12; no test reads this figure.
- Outer diameter = OD + 2 coating + 2 concrete.
- `sinks` equals W > 0.
- No NaN or infinite value, and no missing value, in any numeric output column (the four layer masses and the equivalent density included).

Planted-break tests show that the concrete, SG, F109 and NaN invariants do catch a wrong cell.

## Hand calculations

Areas are π/4 (outer² − inner²), and masses are area × density. W = (Σ masses − ρw Ao) × 9.81, and SG = Σ masses / (ρw Ao). Steel is 7850 kg/m3. All five cells are table nodes.

| Cell | Working | Hand W (N/m) | Hand SG | Module W | Module SG |
|---|---|---|---|---|---|
| H1: 20 in (0.508 m) × 20 mm, bare, empty, water 1025 | Di 0.468. As 0.0306619 m2, so steel 240.696 kg/m. Ao 0.202683 m2, so water 207.750 kg/m. (240.696 − 207.750) × 9.81 = 323.20 | 323.202 | 1.15859 | 323.20219 | 1.1585857 |
| H2: 12.75 in (0.3239 m) × 12.7 mm, 50 mm concrete at 3400, empty | Di 0.2985, Dk 0.4239. As 0.0124163 m2 gives 97.4682 kg/m. Ak 0.0587321 m2 gives 199.689 kg/m. Total 297.157 kg/m. Ao 0.141129 m2 gives 144.657 kg/m. W 1496.02 N/m | 1496.02 | 2.05421 | 1496.0236 | 2.0542142 |
| H3: 30 in (0.762 m) × 20 mm, 5 mm coating at 900, 100 mm concrete at 2250, contents 625 | Dc 0.772, Dk 0.972. Steel 365.977 kg/m, coating 0.012048 × 900 = 10.8432 kg/m, concrete 0.273947 × 2250 = 616.380 kg/m, contents 0.409415 × 625 = 255.885 kg/m. Total 1249.09 kg/m. Water 0.742032 × 1025 = 760.582 kg/m | 4792.21 | 1.64227 | 4792.2111 | 1.6422745 |
| H4: 60 in (1.524 m) × 5 mm, bare, empty, water 1050 | Steel 0.0238604 × 7850 = 187.304 kg/m. Water 1.82415 × 1050 = 1915.35 kg/m. The pipe floats | −16952.2 | 0.0977908 | −16952.172 | 0.09779084 |
| H5: 4.5 in (0.1143 m) × 5 mm, 10 mm coating at 1450, contents 1250, water 1000 | Dc 0.1343. Steel 13.4775 kg/m, coating 0.003905 × 1450 = 5.66225 kg/m, contents 0.00854395 × 1250 = 10.6799 kg/m. Total 29.8197 kg/m. Water 14.1658 kg/m | 153.564 | 2.10504 | 153.56444 | 2.1050444 |

The largest relative difference is 3.7e-6, the rounding of the 6-figure hand values.

## Deckhand MCP tool

The tool `submerged_pipe_weight` is a JavaScript port of `dnv_rp_f109.submerged_weight_per_meter`. It was checked at website commit c6f946f9, the commit the live service reported on 23 Dec 2026, and it was run as that commit's local stdio server. The tool takes one coating, so the 24 table nodes were given to it as follows:

- 7 with the corrosion coating only;
- 7 with concrete only;
- 8 with both layers, given as one coating of the table's equivalent density;
- 2 bare, one of them the node with the lowest SG on the grid (H4, SG 0.0978), which floats.

At all 24 nodes the tool's weight equals the Python F109 function, called with the same arguments, to the last bit. It equals the table's `f109_submerged_weight_n_m` to the last bit at 20 nodes. At the other 4 (both layers) the table now computes the equivalent density with `equivalent_coating_density`. That value differs in the last bit from the density the tool was given, and the weights differ by at most 9.6e-16 × B. At every node the tool is within about 9.6e-16 of the buoyancy of the layered build-up. The tool's coated diameter equals the table's outer diameter. The tool warns exactly where the table says the pipe floats. One more node was called on the live service, and it matched the module's F109 value exactly. The values are in `tests/lookup/data/submerged_weight_deckhand_cells.json`.

## Out-of-range probes

The probes are booleans, a zero density under a positive thickness, and a finite diameter whose square overflows. When the table was first built, seven of the nine were accepted or raised `OverflowError` (#6334, #6335, #6336). #6427 fixed all three on main on 23 Dec 2026. All nine are now refused with the modules' `ValueError`, and they stay as a regression test.

| Function | Input | Result now | Before #6427 |
|---|---|---|---|
| F109 single coating | `D_outer_m=True`, `rho_w_kg_m3=True`, `rho_contents_kg_m3=True` | refused since #6427 | accepted as 1.0 (#6334) |
| F109 single coating | `D_outer_m=1e155` | refused since #6427 | `OverflowError` (#6335) |
| F109 single coating | `rho_coat_kg_m3=0` with a coating | refused | refused |
| Build-up | `steel_od_m=True` | refused | refused |
| Build-up | `steel_od_m=1e155` | refused since #6427 | `OverflowError` (#6335) |
| Build-up | concrete or coating density 0 with a positive thickness | refused since #6427 | accepted (#6336) |

## Sources and assumed values

Every input range is the worker's choice, and every value below is marked **assumed**:

- **Concrete density, 2250 to 3400 kg/m3, and thickness up to 150 mm.** One secondary source gives 2250 to 2600 for ordinary aggregate, 3000 to 3400 for iron-ore aggregate, and 40 to 150 mm thick ([projectmaterials, "What is concrete weight coating"](https://blog.projectmaterials.com/quick-answers/pipes/what-is-concrete-weight-coating/)). No second primary source was found.
- **Steel 7850 kg/m3, seawater 1025 kg/m3, coating densities 900 to 1450 kg/m3.** These are common values. One producer data sheet gives 958 kg/m3 for a polyethylene coating compound ([Borealis Borcoat HE3450, p. 1](https://www.borealisgroup.com/storage/Datasheets/HE3450-PDS-REG_WORLD-EN-V2-PDS-WORLD-21470-PDS_BOREALIS-BORCOAT-HE3450_2_04062024.pdf#page=1)), inside the range; the rest of the coating range stays assumed.
- **Gravity 9.81 m/s2.** The single-coating F109 function fixes it and cites clause 1.5 of DNV-RP-F109 for it; that clause text was not checked. The build-up takes g from its caller, and the table passes 9.81. The current DNV-RP-F109 edition (2021-05, amended 2025-09) was not read.
- **Formulas.** The tables test the module against geometry only (areas times densities). No standard's text is quoted.

## Limits

- The table covers four layers only. Corrosion allowance, absorption, marine growth, field joints and added mass are zero.
- Positive W means the pipe sinks. This is not an on-bottom stability check or a flotation check.
- Concrete density is above water density everywhere on the grid. A concrete lighter than water would make thicker concrete lower the weight; that is physics and outside this table.
